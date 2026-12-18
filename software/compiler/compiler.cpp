#include "compiler.hpp"

#include "declaration.hpp"
#include "debugVersat.hpp"
#include "CEmitter.hpp"

static const int COM_DEBUG_PRINT = 0;

// ======================================
// Constants

readonly COM_Unit COM_Unit_Nil = {.decl = &FUDeclaration_Nil};
readonly COM_Port COM_Port_Nil = {.unit = &COM_Unit_Nil};
readonly COM_ArrayInfo COM_ArrayInfo_Nil = {};
readonly COM_Function COM_Function_Nil = {};
readonly COM_Ent COM_Ent_Nil = {.array = &COM_ArrayInfo_Nil,.unit = &COM_Unit_Nil,.decl = &FUDeclaration_Nil,.func = &COM_Function_Nil};
COM_EntPort COM_EntPort_Nil = {.ent = COM_Ent_Nil};
COM_ConnectInfo COM_ConnectInfo_Nil = {.ent = COM_Ent_Nil};

// ======================================
// Type stuff

bool IsNil(COM_Ent ent){
  bool res = (ent.type == COM_EntType_NIL);
  return res;
}

bool IsNil(COM_ConnectInfo* con){
  bool res = (con == nullptr || con == &COM_ConnectInfo_Nil || IsNil(con->ent));
  return res;
}

bool IsNil(COM_Unit* unit){
  bool res = (unit == nullptr || unit == &COM_Unit_Nil);
  return res;
}

bool COM_Ent_IsVar(COM_EntType in){
  bool res = (in == COM_EntType_LOOP_VAR ||
              in == COM_EntType_ARG_DYN || 
              in == COM_EntType_ARG_NONE || 
              in == COM_EntType_ARG_FIXED || 
              in == COM_EntType_ARG_BUFFER);
  return res;
}

bool COM_Ent_IsArray(COM_EntType in){
  bool res = (in == COM_EntType_MODULE_UNIT_ARRAY);
  return res;
}

bool COM_Ent_IsExpr(COM_EntType in){
  bool res = (in == COM_EntType_LOOP_VAR ||
              in == COM_EntType_GEN_VAR ||
              in == COM_EntType_PARAM ||
              in == COM_EntType_ARG_NONE ||
              in == COM_EntType_ARG_FIXED ||
              in == COM_EntType_ARG_DYN ||
              in == COM_EntType_ARG_BUFFER ||
              in == COM_EntType_FUNC_VAR);

  return res;
}

bool COM_Ent_IsWire(COM_EntType in){
  bool res = (in == COM_EntType_VAR_WITH_STATE ||
              in == COM_EntType_VAR_WITH_CONFIG);
  return res;
}

bool COM_Ent_IsUnitLike(COM_EntType in){
  bool res = (in == COM_EntType_MODULE_UNIT ||
              in == COM_EntType_MERGE_TYPE);
  return res;
}

COM_Unit* COM_Copy(COM_Unit* unit,Arena* out){
  COM_Unit* copied = PushStruct<COM_Unit>(out);
  *copied = *unit;
  copied->next = copied->prev = 0;
  copied->mergeNext = 0;
  copied->name = PushString(out,unit->name);
  return copied;
}

COM_CopyResult COM_Copy(COM_Graph in,bool computeMapping,Arena* out){
  COM_UnitList units = {};
  COM_EdgeList edges = {};

  for(COM_Unit* unit = in.units.head; unit; unit = unit->next){
    COM_Unit* copied = PushStruct<COM_Unit>(out);
    *copied = *unit;
    copied->name = PushString(out,unit->name);

    copied->next = copied->prev = nullptr;

    LL_Append(units.head,units.tail,next,copied);

    unit->general = copied;
  }

  for(COM_Edge* edge = in.edges.head; edge; edge = edge->next){
    COM_Unit* outUnit = (COM_Unit*) edge->out->general;
    COM_Unit* inUnit = (COM_Unit*) edge->in->general;
    
    COM_Edge* newEdge = PushStruct<COM_Edge>(out);
    *newEdge = *edge;
    newEdge->next = 0;
    newEdge->out = outUnit;
    newEdge->in = inUnit;

    LL_Append(edges.head,edges.tail,next,newEdge);

    edge->general = newEdge;
  }

  // Calculate mapping ==========================================================
  COM_UnitMap* unitMapping = 0;
  COM_EdgeMap* edgeMapping = 0;

  if(computeMapping){
    COM_UnitMap* unitTail = 0;
    COM_EdgeMap* edgeTail = 0;
    
    for(COM_Unit* unit = in.units.head; unit; unit = unit->next){
      COM_Unit* mapped = (COM_Unit*) unit->general;
      
      COM_UnitMap* map = PushStruct<COM_UnitMap>(out);
      map->unit0 = unit;
      map->unit1 = mapped;
      LL_Append(unitMapping,unitTail,next,map);
    }

    for(COM_Edge* edge = in.edges.head; edge; edge = edge->next){
      COM_Edge* mapped = (COM_Edge*) edge->general;
      
      COM_EdgeMap* map = PushStruct<COM_EdgeMap>(out);
      map->edge0 = edge;
      map->edge1 = mapped;
      LL_Append(edgeMapping,edgeTail,next,map);
    }
  }

  COM_CopyResult res = {};
  res.result.edges = edges;
  res.result.units = units;
  res.unitMapping = unitMapping;
  res.edgeMapping = edgeMapping;

  COM_ClearGeneralPtr(in.units.head);
  COM_ClearGeneralPtr(in.edges.head);

  return res;
}

bool Equal(COM_Edge lhs,COM_Edge rhs){
  bool res = (lhs.in == rhs.in &&
              lhs.inPort == rhs.inPort &&
              lhs.out == rhs.out &&
              lhs.outPort == rhs.outPort &&
              lhs.delay == rhs.delay
              );

  return res;
}

// ======================================
// Generated naming 

COM_GenName COM_GetValidName(COM_Unit* unitStart,String nameFormat,int index,Arena* out){
  ArenaMark mark = MarkArena(out);

  String possible = {};
  int i = index;
  for(; i < 65536; i += 1){
    possible = PushString(out,"%.*s_%d",UN(nameFormat),i);

    bool exists = 0;
    for(COM_Unit* ptr = unitStart; ptr; ptr = ptr->next){
      if(ptr->name == possible){
        exists = 1;
      }
    }
    
    if(exists){
      PopMark(mark);
      continue;
    }

    break;
  }

  if(i >= 65536){
    // TODO: Better error reporting
    printf("Reached a limit in unit generation, cannot have more that 65536 units\n");
    exit(-1);
  }

  COM_GenName res = {};
  res.name = possible;
  res.index = i;
  return res;
}

// ======================================
// Constant expressions and computations

SYM_Expr COM_SymbolicFromExpressionOrNil(COM_Env* env,SP_Node* node){
  TEMP_REGION(temp,nullptr);

  bool invalid = 0;
  auto Recurse = [&](auto Recurse,SP_Node* top) -> SYM_Expr{
    SYM_Expr res = SYM_Nil;
    
    int opCount = SP_Type_OpCount(top->type);
    
    if(top->type == SP_Type_RANGE){
      opCount = 2;
    }

    SYM_Expr left = {};
    SYM_Expr right = {};

    if(opCount >= 1){
      left = Recurse(Recurse,top->childs);
    }
    if(opCount >= 2){
      if(top->childs && top->childs->next){
        right = Recurse(Recurse,top->childs->next);
      } else {
        opCount = 1;
      }
    }
    Assert(opCount <= 2);

    switch(top->type){
    case SP_Type_ADD:{
      res = left + right;
    } break;
    case SP_Type_SUB:{
      if(opCount == 1){
        res = -right;
      } else {
        res = left - right;
      }
    } break;
    case SP_Type_MUL:{
      res = left * right;
    } break;
    case SP_Type_DIV:{
      res = left / right;
    } break;
      
    case SP_Type_VAR:{
      COM_Ent ent = COM_GetEnt(env,top->token,true);

      if(IsNil(ent)){
        invalid = 1;
      }
      if(!IsNil(ent)){
        int val = ent.currentValue;
        bool found = 1;
        switch(ent.type){
        case COM_EntType_PARAM:{
          res = SYM_Lit(val);
        } break;
        case COM_EntType_GEN_VAR:{
          res = SYM_Lit(val);
        } break;
        case COM_EntType_FUNC_VAR:{
          SP_Node* expr = ent.node;
          res = COM_SymbolicFromExpressionOrNil(env,expr);
        } break;
        default: found = 0;
        }

        if(!found){
          // If the variable exists but does not have a value associated we create a SYM_VAR
          // TODO: This is bad, for a given EntType we can check if its something that can be
          //       converted to a var or not. Some entities have values, some entities do not 
          //       have values but can become vars and some entites do not have either.
          res = SYM_Var(top->token.val);
        }
      }
    } break;

    case SP_Type_RANGE:{
      // NOTE: Handling range in here is kinda sketchy since we shouldnt produce a range
      //       in the first place. Simplifies parser but
      if(!SYM_Equal(left,right)){
        invalid = 1;
        //Assert(false && "Range cannot appear in expressions except if first equals second");
      } else {
        res = left;
      }
    } break;

    case SP_Type_LITERAL:{
      res = SYM_Lit(ParseInt(top->token.val));
    } break;

#if 0
    case SP_Node_ARRAY_ACCESS: {
      Entity ent = GetEntity(top->name);

      if(ent.type == EntityType_VARIABLE_INPUT){
        // TODO: Technically we should recurse but I do not want to convert from Sym_expr back to an integer 
        //       when we can just access this directly.
        MathExpression* index = top->expressions[0];
        Token indexName = index->name;
        Entity indexVal = GetEntity(indexName);

        String fullName = PushString(temp,"%.*s[%d]",UN(top->name.originalData),indexVal.val);
        res = SYM_Var(fullName);
      }
    } break;

    case SP_Node_ACCESS:  Assert(false);
#endif

    case SP_Type_FUNC_CALL: {
      String funcName = top->token.val;

      SP_Node* firstArg = top->childs;
      SP_Node* secondArg = top->childs->next;

      if(funcName == "Duty"){
        res = SYM_Duty(Recurse(Recurse,firstArg),Recurse(Recurse,secondArg));
      } else {
        // Compile computation ========================================================
        int count = 0;
        for(SP_Node* arg = firstArg; arg; arg = arg->next){
          count += 1;
        }

        Array<SYM_Expr> argsAsExpr = PushArray<SYM_Expr>(temp,count);
        int index = 0;
        for(SP_Node* arg = firstArg; arg; index++,arg = arg->next){
          argsAsExpr[index] = COM_SymbolicFromExpressionOrNil(env,arg);
          if(IsNil(argsAsExpr[index])){
            invalid = 1;
          }
        }
        
        // Check if already exists / reuse ============================================
        COM_CompNode* found = 0;
        for(COM_CompNode* node = env->compHead; node; node = node->next){
          bool equal = 1;

          if(node->funcName != funcName){
            equal = 0;
          }

          if(node->args.size != argsAsExpr.size){
            equal = 0;
          }

          for(int i = 0; i < node->args.size; i++){
            if(!SYM_Equal(argsAsExpr[i],node->args[i])){
              equal = 0;
            }
          }

          if(equal){
            found = node;
            break;
          }
        }

        if(!found){
          

#if 1
          bool funcFound = 0;

          auto args = argsAsExpr;
          SYM_Expr varValue = SYM_Nil;
          if(!funcFound && funcName == "RangeSize"){
            funcFound = 1;
            SYM_Expr trueStart = args[0];
            SYM_Expr trueEnd = args[1];
            SYM_Expr nUnits = args[2];
            SYM_Expr index = args[3];

            //CheckIfUsed(trueStart);
            //CheckIfUsed(trueEnd);
            //CheckIfUsed(count);
            //CheckIfUsed(index);
            auto b = StartString(temp);
            b->PushString("VW_SIZE(");
            b->PushString(SYM_Repr(trueStart,temp));
            b->PushString(",");
            b->PushString(SYM_Repr(trueEnd,temp));
            b->PushString(",");
            b->PushString(SYM_Repr(nUnits,temp));
            b->PushString(",");
            b->PushString(SYM_Repr(index,temp));
            b->PushString(")");
            String asStr = PushString(temp,b);

            res = SYM_Var(asStr);
#if 0      
            SYM_Expr trueSize = trueEnd - trueStart;
            SYM_Expr mod = trueSize % nUnits;
            SYM_Expr workSize = SYM_FloorDiv(trueSize,nUnits) + (index + SYM_1 <= mod);

            varValue = SYM_Reduce(workSize);
            res = varValue;
#endif
          }
          if(!funcFound && funcName == "RangeLow"){
            funcFound = 1;
            SYM_Expr trueStart = args[0];
            SYM_Expr trueEnd = args[1];
            SYM_Expr nUnits = args[2];
            SYM_Expr index = args[3];

            //CheckIfUsed(trueStart);
            //CheckIfUsed(trueEnd);
            //CheckIfUsed(count);
            //CheckIfUsed(index);

            auto b = StartString(temp);
            b->PushString("VW_LOW(");
            b->PushString(SYM_Repr(trueStart,temp));
            b->PushString(",");
            b->PushString(SYM_Repr(trueEnd,temp));
            b->PushString(",");
            b->PushString(SYM_Repr(nUnits,temp));
            b->PushString(",");
            b->PushString(SYM_Repr(index,temp));
            b->PushString(")");
            String asStr = PushString(temp,b);

            res = SYM_Var(asStr);

#if 0      
            SYM_Expr trueSize = trueEnd - trueStart;
            SYM_Expr mod = trueSize % nUnits;
            SYM_Expr workSize = SYM_FloorDiv(trueSize,nUnits) + (index + SYM_1 <= mod);
            SYM_Expr firstVal = index * workSize + mod * (mod < (index + SYM_1));

            SYM_Expr final = SYM_Max(firstVal,trueStart);

            varValue = SYM_Reduce(final);
            res = varValue;
#endif
          }
          if(!funcFound && funcName == "RangeHigh"){
            funcFound = 1;
            SYM_Expr trueStart = args[0];
            SYM_Expr trueEnd = args[1];
            SYM_Expr nUnits = args[2];
            SYM_Expr index = args[3];

            //CheckIfUsed(trueStart);
            //CheckIfUsed(trueEnd);
            //CheckIfUsed(count);
            //CheckIfUsed(index);

            auto b = StartString(temp);
            b->PushString("VW_HIGH(");
            b->PushString(SYM_Repr(trueStart,temp));
            b->PushString(",");
            b->PushString(SYM_Repr(trueEnd,temp));
            b->PushString(",");
            b->PushString(SYM_Repr(nUnits,temp));
            b->PushString(",");
            b->PushString(SYM_Repr(index,temp));
            b->PushString(")");
            String asStr = PushString(temp,b);

            res = SYM_Var(asStr);

#if 0      
            SYM_Expr trueSize = trueEnd - trueStart;
            SYM_Expr mod = trueSize % nUnits;
            SYM_Expr workSize = SYM_FloorDiv(trueSize,nUnits) + (index + SYM_1 <= mod);
            SYM_Expr firstVal = index * workSize + mod * (mod < (index + SYM_1));

            SYM_Expr final = SYM_Max(firstVal,trueStart);
            SYM_Expr plusSize = final + workSize;

            varValue = SYM_Reduce(plusSize);
            res = varValue;
#endif
          }

          if(!funcFound){
            invalid = 1;
          }
#endif

#if 0
          Array<SYM_Expr> storedArgs = CopyArray(argsAsExpr,env->arena);
          String entityName = PushString(env->arena,"%.*s_%d",UN(funcName),env->compIndex);
          env->compIndex += 1;

          COM_CompNode* node = PushStruct<COM_CompNode>(env->arena);
          node->funcName = PushString(env->arena,funcName);
          node->args = storedArgs;
          node->varName = entityName;
          LL_Append(env->compHead,env->compTail,next,node);
        
          COM_Ent* ent = COM_PushEnt(env,entityName,COM_EntType_COMP);
          res = SYM_Var(entityName);
#endif

        }

        if(found){
          res = SYM_Var(found->varName);
        }
      }
    } break;

    default: invalid = 1; //NOT_IMPLEMENTED();
    }

    return res;
  };

  SYM_Expr res = Recurse(Recurse,node);

  if(invalid){
    res = SYM_Nil;
  }

  return res;
}

COM_ConstantResult COM_ComputeConstantValue(COM_Env* env,SP_Node* node){
  SYM_Expr asSym = COM_SymbolicFromExpressionOrNil(env,node);
  SYM_EvaluateResult eval = SYM_ConstantEvaluate(asSym);

  COM_ConstantResult res = {};
  res.value = eval.result;
  res.nonConstant = eval.nonConstantValue;
  res.divByZero = eval.divByZero;

  res.anyError = (res.nonConstant || res.divByZero);
  return res;
}

// ======================================
// Compilation helpers

COM_ConnectInfoList COM_UnpackVarGroup(COM_Env* env,SP_Node* top,Arena* out){
  TEMP_REGION(temp,out);

  COM_Ent var = COM_Ent_Nil;

  int size = 0;
  COM_ConnectInfo* head = 0;
  COM_ConnectInfo* tail = 0;
    
  for(SP_Node* ptr = top->childs; ptr; ptr = ptr->next){
    COM_ConnectInfo* storedTail = tail;

    switch(ptr->type){
    case SP_Type_VAR:{
      var = COM_GetEnt(env,ptr->token,false);
      COM_ConnectInfo* info = PushStruct<COM_ConnectInfo>(out);

      info->ent = var;
      size += 1;

      LL_Append(head,tail,next,info);
    } break;
    case SP_Type_PORT_ACCESS:
    case SP_Type_DELAY_ACCESS:
    case SP_Type_ARRAY_ACCESS:{
      // NOTE: We are assuming that we do not support var groups with multiple ranges.
      //       Something like: {A[0..X],B[0..Y]} -> C[0..W]; is not supported.
      //       To properly implement something like this we would need to move this outside.

#if 1
      auto b = PushList<SP_Node*>(temp);
      for(SP_Node* child = ptr; child; child = child->childs){
        *b->PushElem() = child;
      }
      Array<SP_Node*> exprs = PushArray(temp,b);
      ReverseInPlace(exprs);

      // First expression must be a var. 
      Assert(exprs[0]->type == SP_Type_VAR);
      var = COM_GetEnt(env,exprs[0]->token,false);

      // Handle array accesses ======================================================
      int index = 1;
      for(; index < exprs.size; index++){
        SP_Node* node = exprs[index];

        if(node->type == SP_Type_ARRAY_ACCESS){
          SP_Node* expr = node->childs->next;
          COM_RangeValues range = COM_CalculateRange(env,expr);

          if(!range.constant || range.low != range.high){
            COM_ReportError(env,"We do not support range expressions, Use for loops",expr);
            //NOT_IMPLEMENTED();
          }
          
          var = COM_ArrayAccess(env,var,range.low);
        } else {
          break;
        }
      }

      int lastIndex = exprs.size - 1;
      if(index < lastIndex){
        COM_ReportError(env,"Cannot handle more than one port or delay expression",exprs[exprs.size - 1]);
      }

      if(index == lastIndex){
        // Handle delay or port ranges ================================================
        SP_Node* lastNode = exprs[lastIndex];
        SP_Node* expr = lastNode->childs->next;
        COM_RangeValues range = COM_CalculateRange(env,expr);

        for(int i = range.low; i < range.high + 1; i++){
          COM_ConnectInfo* con = PushStruct<COM_ConnectInfo>(out);
          con->ent = var;
        
          switch(ptr->type){
          case SP_Type_PORT_ACCESS: con->port = i; break;
          case SP_Type_DELAY_ACCESS: con->delay = i; break;
          }

          size += 1;
          LL_Append(head,tail,next,con);
        }
      } else {
        COM_ConnectInfo* con = PushStruct<COM_ConnectInfo>(out);
        con->ent = var;

        size += 1;
        LL_Append(head,tail,next,con);
      }
#else
      Assert(ptr->childs->type == SP_Type_VAR);
      var = COM_GetEnt(env,ptr->childs->token,false);

      SP_Node* expr = ptr->childs->next;
      COM_RangeValues range = COM_CalculateRange(env,expr);
      
      for(int i = range.low; i < range.high + 1; i++){
        COM_ConnectInfo* con = PushStruct<COM_ConnectInfo>(out);

        if(ptr->type == SP_Type_RANGE_ACCESS){
          TEST_MARK_VAL(SF("%d",range.high));
        }
        
        con->ent = var;
        
        switch(ptr->type){
        case SP_Type_PORT_ACCESS: con->port = i; break;
        case SP_Type_DELAY_ACCESS: con->delay = i; break;
        case SP_Type_RANGE_ACCESS: con->ent = COM_ArrayAccess(env,var,i); break;
        }

        size += 1;
        LL_Append(head,tail,next,con);
      }
#endif
    } break;
    };

  }

  if(!head){
    COM_ReportError(env,"Problem computing access");
  }

  COM_ConnectInfoList res = {};
  res.head = head;
  res.tail = tail;
  res.size = size;
  return res;
};

COM_RangeValues COM_CalculateRange(COM_Env* env,SP_Node* range){
  COM_ConstantResult lowVal = {};
  COM_ConstantResult highVal = {};
  if(range->type == SP_Type_RANGE){
    lowVal = COM_ComputeConstantValue(env,range->childs);
    highVal = COM_ComputeConstantValue(env,range->childs->next);

    if(lowVal.divByZero || highVal.divByZero){
      COM_ReportError(env,"Div by zero detected",range);
    }

    if(lowVal.nonConstant || highVal.nonConstant){
      COM_ReportError(env,"Range must be a constant expression",range);
    }
  } else if(SP_Type_IsExpr(range->type)){
    lowVal = highVal = COM_ComputeConstantValue(env,range);
  } else {
    COM_ReportError(env,"Unknown construct inside range, expected expression or range",range);
  }

  COM_RangeValues res = {};
  res.low = lowVal.value;
  res.high = highVal.value;
  res.error = lowVal.divByZero || highVal.divByZero;
  res.constant = !(lowVal.nonConstant || highVal.nonConstant);
  return res;
}

COM_Ent COM_ResolveEntity(COM_Env* env,SP_Node* varAccessNode,bool canFail){
  COM_Ent res = COM_Ent_Nil;
  if(varAccessNode){
    SP_Node* node = varAccessNode;

    if(IsNil(res) && node->type == SP_Type_FUNC_CALL){
      SP_Node* varNode = node->childs;
      SP_Node* argHead = node->childs->next;

      COM_Ent var = COM_ResolveEntity(env,varNode,false);

      String funcName = node->token.val;
      COM_Function* func = &COM_Function_Nil;
      for(COM_FunctionNode* f = var.decl->funcs; f; f = f->next){
        if(f->v.name == funcName){
          func = &f->v;
          break;
        }
      }

      res = var;
      res.type = COM_EntType_FUNCTION_CALL;
      res.node = argHead;
      res.func = func;
    }

    if(IsNil(res) && SP_Type_IsVarAccess(node->type)){
      switch(node->type){
      case SP_Type_VAR:{
        res = COM_GetEnt(env,node->token,canFail);
      } break;
      case SP_Type_HIER_ACCESS:{
        COM_Ent varSide = COM_ResolveEntity(env,node->childs,false);
        Token access = node->token;
        String name = access.val;
        FUDeclaration* decl = varSide.decl;

        COM_EntType type = {};
        String wireOrStateName = varSide.wireOrStateName;
        Direction dir = varSide.dir;
        int port = varSide.port;
        COM_Function* func = varSide.func;

        if(!type && varSide.type == COM_EntType_FUNCTION && varSide.func->type == COM_FunctionType_STATE){
          type = COM_EntType_STATE_ACCESS;
          wireOrStateName = access.val;
          func = varSide.func;
        }

        if(!type){
          for(COM_FunctionNode* node = decl->funcs; node; node = node->next){
            if(node->v.name == name){
              type = COM_EntType_FUNCTION;
              func = &node->v;
              break;
            }
          }
        }

        if(!type){
          if(name == "out0"){ dir = Direction_OUTPUT; port = 0; }
          if(name == "out1"){ dir = Direction_OUTPUT; port = 1; }
          if(name == "in0") { dir = Direction_INPUT;  port = 0; }
          if(name == "in1") { dir = Direction_INPUT;  port = 1; }

          if(dir != Direction_NONE){
            type = COM_EntType_VAR_WITH_VIRTUAL_MEM;
          }
        }
      
        if(!type){
          for(Wire w : decl->configs){
            if(w.name == name){
              type = COM_EntType_VAR_WITH_CONFIG;
              wireOrStateName = w.name;
              break;
            }
          }
        }

        if(!type){
          for(Wire w : decl->states){
            if(w.name == name){
              type = COM_EntType_VAR_WITH_STATE;
              wireOrStateName = w.name;
              break;
            }
          }
        }

        if(!type){
          printf("Entity: %.*s\n",UN(varSide.name));
          COM_ReportError(env,"Entity does not contain the following value",access);
          printf("Available configs:\n");
          for(Wire w : decl->configs){
            printf("%.*s\n",UN(w.name));
          }
          printf("Available states:\n");
          for(Wire w : decl->states){
            printf("%.*s\n",UN(w.name));
          }
        }

        res = varSide;
        res.type = type;
        res.wireOrStateName = wireOrStateName;
        res.dir = dir;
        res.port = port;
        res.func = func;
      } break;
      case SP_Type_ARRAY_ACCESS:{
        COM_Ent varSide = COM_ResolveEntity(env,node->childs,canFail);
        if(!IsNil(varSide)){
          SP_Node* rangeExpr = SP_GetRangeExpression(node);
    
          COM_ConstantResult val = COM_ComputeConstantValue(env,rangeExpr);

          if(!val.divByZero){
            bool constant = !val.nonConstant;

            if(constant){
              if(COM_Ent_IsArray(varSide.type)){
                res = COM_ArrayAccess(env,varSide,val.value);
              } else {
                res = varSide;
                res.leftoverRange = rangeExpr;
              }
            }

            if(!constant){
              if(COM_Ent_IsArray(varSide.type)){
                COM_ReportError(env,"Cannot have a non constant expression inside an array access",rangeExpr);
              } else {
                res = varSide;
                res.leftoverRange = rangeExpr;
              }
            }
          }
        }
      } break;
      default: NOT_IMPLEMENTED();
      }
    }
  }

  return res;
}

COM_EntPort COM_InstantiateExpression(COM_Env* env,SP_Node* top,Arena* out){
  TEMP_REGION(temp,out);

  bool isOperation = SP_Type_IsOperation(top->type);

  COM_Ent ent = COM_Ent_Nil;
  int port = 0;
  int delay = 0;

  if(isOperation){
    int opCount = SP_Type_OpCount(top->type);
    String typeName = SP_Type_Name(top->type);

    COM_EntPort lhs = COM_EntPort_Nil;
    COM_EntPort rhs = COM_EntPort_Nil;

    if(opCount >= 1){
      lhs = COM_InstantiateExpression(env,top->childs,out);
    }
    if(opCount >= 2){
      rhs = COM_InstantiateExpression(env,top->childs->next,out);
    }

    FUDeclaration* decl = DECL_GetType(typeName,{});
    if(IsNil(decl)){
      COM_ReportError(env,SF("Did not find declaration '%.*s'",UN(typeName)));
    }
    
    COM_Unit* unit = COM_PushUnit(&env->graph,SF("%.*s_%d",UN(typeName),env->tempIndex++),decl,env->outArena);

    COM_Ent* entPtr = COM_PushEnt(env,unit,COM_EntType_GENERATED_UNIT);
    ent = *entPtr;

    COM_Connect(env,lhs.ent,lhs.port,ent,0,lhs.delay);
    COM_Connect(env,rhs.ent,rhs.port,ent,1,rhs.delay);
  } else {
    switch(top->type){
    case SP_Type_FUNC_CALL:{
      String funcName = top->token.val;
      SP_Node* args = top->childs;

      bool found = 0;
      if(funcName == "Reduce"){
        found = 1;
        
        SP_Node* toReduce = args;
        String type = args->next->token.val;
        FUDeclaration* decl = DECL_GetType(type,{});

        auto b = PushList<SP_Node*>(temp);
        for(SP_Node* child = toReduce; child; child = child->childs){
          *b->PushElem() = child;
        }
        Array<SP_Node*> exprs = PushArray(temp,b);
        ReverseInPlace(exprs);

        SP_Node* varNode = exprs[0];
        Array<SP_Node*> ranges = Offset(exprs,1);
        Assert(varNode->type == SP_Type_VAR);
        
        int size = ranges.size;
        Array<int> dims = PushArray<int>(temp,size);
        Array<int> dimsStart = PushArray<int>(temp,size);
        Array<int> dimsEnd = PushArray<int>(temp,size);
        bool error = false;

        for(int i = 0; i < size; i++){
          SP_Node* rangeExpr = SP_GetRangeExpression(ranges[i]);
          COM_RangeValues val = COM_CalculateRange(env,rangeExpr);

          dims[i]      = val.low;
          dimsStart[i] = val.low;
          dimsEnd[i]   = val.high;
          error       |= !val.constant || val.error;
        }
        
        COM_Ent originalVar = COM_GetEnt(env,varNode->token,false);

        auto varList = PushList<COM_Ent>(temp);
        for(; DIM_IsValid(dims,dimsEnd); DIM_IncrementInPlace(dims,dimsStart,dimsEnd)){
          COM_Ent var = originalVar;
          for(int index : dims){
            var = COM_ArrayAccess(env,var,index);
          }

          *varList->PushElem() = var;
        }
        Array<COM_Ent> vars = PushArray(temp,varList);
        Array<COM_Ent> nextVars = PushArray<COM_Ent>(temp,vars.size);

        // Tree shaped instanciation of units.
        while(vars.size > 1){
          int nextAmountOfUnits = 0;
          int index = 0;
          int genNameIndex = 0;
          while(index < vars.size){
            if(index + 2 <= vars.size){
              COM_Ent lhs = vars[index];
              COM_Ent rhs = vars[index+1];

              COM_GenName genName = COM_GetValidName(env->graph.units.head,decl->name,genNameIndex,out);
              genNameIndex = genName.index + 1;

              COM_Unit* join = COM_PushUnit(&env->graph,genName.name,decl,out);
              COM_Ent* ent = COM_PushEnt(env,genName.name,COM_EntType_GENERATED_UNIT);
              ent->unit = join;
              ent->decl = join->decl;

              COM_Edge* lhsEdge = COM_PushEdge(&env->graph,out);
              COM_Edge* rhsEdge = COM_PushEdge(&env->graph,out);

              lhsEdge->out = lhs.unit;
              lhsEdge->in = join;
              lhsEdge->inPort = 0;

              rhsEdge->out = rhs.unit;
              rhsEdge->in = join;
              rhsEdge->inPort = 1;

              nextVars[nextAmountOfUnits++] = *ent;
              index += 2;
            } else {
              nextVars[nextAmountOfUnits++] = vars[index];
              index += 1;
            }            
          }
          
          vars = nextVars;
          vars.size = nextAmountOfUnits;
          nextVars.size = nextAmountOfUnits;
        }
        
        ent = vars[0];
      }

      if(!found){
        COM_ReportError(env,"Unkown function name",top);
      }
    } break;
    case SP_Type_LITERAL:{
      NOT_IMPLEMENTED("TODO");
    } break;
    case SP_Type_VAR:{
      ent = COM_GetEnt(env,top->token,false);
    } break;
    case SP_Type_DELAY_ACCESS:{
      COM_EntPort entPort = COM_InstantiateExpression(env,top->childs,out);
      SP_Node* expr = SP_GetRangeExpression(top);

      COM_ConstantResult delayConst = COM_ComputeConstantValue(env,expr);

      if(delayConst.anyError){
        COM_ReportError(env,"Error evaluating delay value, needs to be constant",expr);
      } else {
        ent = entPort.ent;
        port = entPort.port;
        delay = delayConst.value;
      }
    } break;
    case SP_Type_PORT_ACCESS:{
      SP_Node* var = top->childs;
      Assert(var->type == SP_Type_VAR);

      SP_Node* expr = SP_GetRangeExpression(top);
      
      COM_RangeValues range = COM_CalculateRange(env,expr);

      if(!range.error && range.low != range.high){
        COM_ReportError(env,"Cannot have range expressions inside expressions",expr);
      }
      
      ent = COM_GetEnt(env,var->token,false);
      port = range.low;
    } break;

    case SP_Type_ARRAY_ACCESS:{
      COM_Ent varSide = COM_ResolveEntity(env,top->childs,false);
      SP_Node* accessExpr = SP_GetRangeExpression(top);

      COM_ConstantResult res = COM_ComputeConstantValue(env,accessExpr);

      if(res.nonConstant){
        COM_ReportError(env,"Array accesses need to resolve to a constant value",accessExpr);
      }

      ent = COM_ArrayAccess(env,varSide,res.value);
      port = 0;
    } break;

    default: NOT_IMPLEMENTED();
    }
  }

  COM_EntPort res = {};
  res.ent = ent;
  res.port = port;
  res.delay = delay;

  return res;
};

COM_FunctionNode* COM_CompileFunction(COM_Env* env,SP_Node* topNode,String moduleName,bool isMerge,Arena* out){
  TEMP_REGION(temp,out);

  SP_Node* ptr = topNode;
  String funcName = PushString(out,ptr->token.val);

  bool isState  = (ptr->type == SP_Type_FUNC_STATE);
  bool isConfig = (ptr->type == SP_Type_FUNC_CONFIG);
  bool isMem =    (ptr->type == SP_Type_FUNC_MEM);
      
  bool debug = 0;
  bool sim = 0;

  // Start new env scope ========================================================
  COM_PushScope(env);
  defer{COM_PopScope(env);};

  // Process arguments and get statements =======================================
  bool isInherit = 0;
  auto paramList = PushList<COM_FuncParam>(temp);
  SP_Node* stmtGroup = nullptr;
  for(SP_Node* input = ptr->childs; input; input = input->next){
    bool handled = 1;
        
    COM_EntType type = {};
        
    switch(input->type){
    case SP_Type_MODIFIER_DEBUG: debug = 1; break;
    case SP_Type_MODIFIER_SIM: sim = 1; break;

    case SP_Type_FUNC_TYPE_DYN:     if(type == COM_EntType_NIL) type = COM_EntType_ARG_DYN; // fallthrough
    case SP_Type_FUNC_TYPE_NONE:    if(type == COM_EntType_NIL) type = COM_EntType_ARG_NONE; // fallthrough
    case SP_Type_FUNC_TYPE_FIXED:   if(type == COM_EntType_NIL) type = COM_EntType_ARG_FIXED; // fallthrough
    case SP_Type_FUNC_TYPE_BUFFER:{ if(type == COM_EntType_NIL) type = COM_EntType_ARG_BUFFER; // fallthrough
          Token varName = input->token;
          COM_PushEnt(env,varName,type);

          COM_FuncParam* arg = paramList->PushElem();
          arg->name = PushString(out,varName.val);
          arg->type = COM_ArgType_SIMPLE;
          arg->isDyn = (type == COM_EntType_ARG_DYN);

          if(type == COM_EntType_ARG_BUFFER){
            arg->type = COM_ArgType_ADDR;
          }
    } break;
    case SP_Type_STMT_LIST: stmtGroup = input; break;
    case SP_Type_INHERIT: isInherit = 1; break;
    default: handled = 0;
    };
    Assert(handled);

    if(stmtGroup){
      break;
    }
  }
  Array<COM_FuncParam> params = PushArray<COM_FuncParam>(out,paramList);
      
  // NOTE We always have a stmt group even if function is empty =================
  Assert((stmtGroup && stmtGroup->next == nullptr) || isInherit);

  auto structList = PushList<COM_Struct>(temp);
  auto structElems = PushList<COM_StructElem>(temp);

  FUDeclaration* mergeDeclarationToActivate = 0;
  COM_Stmt* stmtHead = 0;
  COM_Stmt* stmtTail = 0;
  COM_Function inheritedFunc = {};
  if(isInherit){
    COM_Ent ent = COM_ResolveEntity(env,topNode->childs->childs,false);
    inheritedFunc = *ent.func;

    inheritedFunc.name = PushString(out,funcName);

    if(isMerge){
      mergeDeclarationToActivate = ent.decl;
    }

    // Add module name to every assign stmt that has an lhs =======================
    for(COM_Stmt* stmt = inheritedFunc.stmts; stmt; stmt = stmt->next){
      COM_Stmt* copy = PushStruct<COM_Stmt>(out);
      *copy = *stmt;
      copy->next = 0;

      FULL_SWITCH(copy->type){
      case COM_StmtType_NIL:{
        ENTER_DEBUG();
      } break;
      case COM_StmtType_DECLARE:{
        NOT_IMPLEMENTED("yet");
      } break;
      case COM_StmtType_ASSIGN_VALUE:{
        copy->asAssignValue.lhs = ent.name + copy->asAssignValue.lhs;
      } break;
      case COM_StmtType_ASSIGN_EXPR:{
        copy->asAssignExpr.lhs = ent.name + copy->asAssignExpr.lhs;
      } break;
      case COM_StmtType_ADDR_GEN:{
        copy->asAddr.unitName = ent.name + copy->asAddr.unitName;
      } break;
      case COM_StmtType_MEM_COPY:{
        copy->asMem.unitAddressName = PushString(out,"%.*s_%.*s",UN(ent.name),UN(copy->asMem.unitAddressName));
      } break;
    }

      LL_Append(stmtHead,stmtTail,next,copy);
    }
    inheritedFunc.stmts = stmtHead;
  } else {
    struct Work{
      Work* next;
      Work* prev;
      SP_Node* node;

      bool isGenLoop;
      bool isForLoop;

      String loopVariable;
    
      // For loop (Sym is calculated from Node at the start of processing since loop bounds can depend on gen values)
      SP_Node* startNode;
      SP_Node* endNode;
      SYM_Expr startSym;
      SYM_Expr endSym;
    
      // Gen loop
      int genStart;
      int genEnd;
      int genCurrentValue;
    };

    Work *queueHead = 0,*queueTail = 0;
  
    Work start = {.node = stmtGroup};
    FIFO_Push(queueHead,queueTail,next,prev,&start);

    while(queueTail != 0){
      Work* top = queueTail;
    
      SP_Node* node = top->node;
      if(!node){
        node = &SP_Node_Nil;
      }

      // We can always clear these since any for loop will never
      // be on the top of the FIFO until it needs to be processed
      // at which point it pushes a new work to the top.
      top->isGenLoop = 0;
      top->isForLoop = 0;
    
      // End of the list
      if(IsNil(node)){
        if(top != &start){
          COM_PopScope(env);
        }

        FIFO_Pop(queueHead,queueTail,next,prev);
        if(queueTail && queueTail->node){
          queueTail->node = queueTail->node->next;
          continue;
        }
      }
    
      if(node->type == SP_Type_STMT_LIST){
        top->node = node->childs;
        continue;
      }

      if(node->type == SP_Type_FOR_LOOP || node->type == SP_Type_GEN_LOOP){
        // Unpack =====================================================================
        Token loopVar = node->token;

        SP_Node* rangeExpr = node->childs;
        Assert(rangeExpr->type == SP_Type_RANGE);

        SP_Node* start = rangeExpr->childs;
        SP_Node* end = rangeExpr->childs->next;

        COM_EntType loopVarType = COM_EntType_LOOP_VAR;
        if(node->type == SP_Type_GEN_LOOP){
          loopVarType = COM_EntType_GEN_VAR;
        }

        top->isGenLoop = (loopVarType == COM_EntType_GEN_VAR);
        top->isForLoop = (loopVarType == COM_EntType_LOOP_VAR);
        top->loopVariable = loopVar.val;

        if(top->isForLoop){
          top->startNode = start;
          top->endNode = end;

          // Record if function argument is used on loop expression =====================
          SP_NodeList flattenedStart = SP_Flatten(top->startNode,temp);
          SP_NodeList flattenedEnd = SP_Flatten(top->endNode,temp);
          flattenedStart.tail->next = flattenedEnd.head;

          for(SP_NodeNode* n = flattenedStart.head; n; n = n->next){
            SP_Node* node = n->node;
            if(node->type == SP_Type_VAR){
              String name = node->token.val;
              for(COM_FuncParam& p : params){
                if(p.name == name){
                  p.usedOnLoopExpressions = true;
                }
              }
            }
          }
        }
        if(top->isGenLoop){
          COM_ConstantResult startVal = COM_ComputeConstantValue(env,start);
          COM_ConstantResult endVal   = COM_ComputeConstantValue(env,end);

          top->genStart = startVal.value;
          top->genEnd = endVal.value;
          top->genCurrentValue = top->genStart;
          bool genError = startVal.anyError || endVal.anyError;
        }

        // Start new scope with loop var ==============================================
        COM_PushScope(env);
        COM_PushEnt(env,loopVar.val,loopVarType);

        Work* newWork = PushStruct<Work>(temp);
        newWork->node = top->node->childs->next;
        FIFO_Push(queueHead,queueTail,next,prev,newWork);
        continue;
      }

      if(node->type == SP_Type_FUNC_VAR){
        Token varName = node->token;
        SP_Node* expr = node->childs;

        COM_Ent* ent = COM_PushEnt(env,varName,COM_EntType_FUNC_VAR);
        ent->node = expr;
      
        top->node = node->next;
        continue;
      }

      if(node->type == SP_Type_EQUALITY || node->type == SP_Type_FUNC_CALL){
        top->node = node->next;
      
        int size = 0;
        for(Work* ptr = queueTail->prev; ptr; ptr = ptr->prev){
          size += 1;
        }

        int amountOfGenLoops = 0;

        Array<Work*> works = PushArray<Work*>(temp,size);
        int index = 0;
        for(Work* ptr = queueTail->prev; ptr; ptr = ptr->prev){
          if(!ptr->isForLoop && !ptr->isGenLoop){
            Assert(false);
          }
          works[index++] = ptr;

          if(ptr->isGenLoop){
            amountOfGenLoops += 1;
          }
        }
        ReverseInPlace(works);
      
        // Check if gen dims exist (a loop of zero should not fire) ===================
        bool positiveGenExists = 1;
        for(Work* w : works){
          if(w->isGenLoop){
            if(w->genStart >= w->genEnd){
              positiveGenExists = 0;
              break;
            }
          }
        }

        // Iterate dims
        if(positiveGenExists || amountOfGenLoops == 0){

          bool didIncrementGen = 0;
          do{

            // Update loop values and boundaries ==========================================
            auto forLoopList = PushList<AddressGenForDef>(temp);
            for(Work* ptr : works){
              if(ptr->isGenLoop){
                COM_Ent* genVar = COM_GetExistingEnt(env,ptr->loopVariable);
                genVar->currentValue = ptr->genCurrentValue;
              }

              // NOTE: This needs to be in here since gen vars can appear inside loop bound =
              if(ptr->isForLoop){
                ptr->startSym = COM_SymbolicFromExpressionOrNil(env,ptr->startNode);
                ptr->endSym = COM_SymbolicFromExpressionOrNil(env,ptr->endNode);

                AddressGenForDef* loop = forLoopList->PushElem();
                loop->loopVariable = ptr->loopVariable;
                loop->startNode = ptr->startNode;
                loop->endNode = ptr->endNode;
                loop->startSym = ptr->startSym;
                loop->endSym = ptr->endSym;
              }
            }
            Array<AddressGenForDef> forLoops = PushArray(out,forLoopList);
         
            SP_Node* equalityOrFunction = node;
            SP_Node* lhsNode = equalityOrFunction->childs;
            SP_Node* rhsNode = equalityOrFunction->childs ? equalityOrFunction->childs->next : 0;

            if(!lhsNode) lhsNode = &SP_Node_Nil;
            if(!rhsNode) rhsNode = &SP_Node_Nil;

            // Unpack entities ============================================================
            COM_Ent lhsEnt = COM_ResolveEntity(env,lhsNode,true);
            COM_Ent rhsEnt = COM_ResolveEntity(env,rhsNode,true);
        
            // TODO: We need to be able to convert a lhsNode/rhsNode into an expression while 
            //       being able to handle error. Right now we assume that we have an expression
            //       depending on other parts of the rule and the function that converts an 
            //       expression into a symbolic cannot return an error.
            SYM_Expr lhsExpr = COM_SymbolicFromExpressionOrNil(env,lhsNode);
            SYM_Expr rhsExpr = COM_SymbolicFromExpressionOrNil(env,rhsNode);

            bool ignore = false;
            COM_Stmt* stmt = nullptr;

            // Handle single functions (config and mem) =====================================
            if(!stmt && lhsEnt.type == COM_EntType_FUNCTION_CALL){
              String unitName = lhsEnt.name;
              COM_Function* func = lhsEnt.func;

              if(isMerge){
                if(mergeDeclarationToActivate && lhsEnt.decl != mergeDeclarationToActivate){
                  COM_ReportError(env,"Trying to configure two different merge types at the same time",lhsNode);
                }
          
                mergeDeclarationToActivate = lhsEnt.decl;
              }

              // We handle stmt creating in here automatically
              ignore = 1;

              // Map arg to parameter =======================================================
              TrieMap<String,SYM_Expr>* paramToArg = PushTrieMap<String,SYM_Expr>(temp);

              int size = 0;
              for(SP_Node* ptr = lhsEnt.node; ptr; ptr = ptr->next){
                size += 1;
              }
              Array<SP_Node*> args = PushArray<SP_Node*>(temp,size);
              int index = 0;
              for(SP_Node* ptr = lhsEnt.node; ptr; ptr = ptr->next){
                args[index++] = ptr;
              }        

              for(int i = 0; i < MIN(args.size,func->params.size); i++){
                COM_FuncParam param = func->params[i];
                SP_Node* arg = args[i];

                SYM_Expr argAsExpr = COM_SymbolicFromExpressionOrNil(env,arg);
                paramToArg->Insert(param.name,argAsExpr);
              }

              if(args.size != func->params.size){
                // TODO: Better error reporting
                COM_ReportError(env,SF("Number of arguments does not match function parameter count '%d' args against '%d' parameters (%.*s)",args.size,func->params.size,UN(func->name)),{});
              }
            
              // Need to map the function to our side =======================================
              for(COM_Stmt* node = func->stmts; node; node = node->next){
                FULL_SWITCH(node->type){
                case COM_StmtType_NIL: Assert(false); break;
                case COM_StmtType_DECLARE: {
                  COM_Stmt* stmt = PushStruct<COM_Stmt>(out);
                  stmt->type = COM_StmtType_DECLARE;
                  stmt->asDeclare.lhsName = node->asDeclare.lhsName;
                  stmt->asDeclare.expr = SYM_Replace(node->asDeclare.expr,paramToArg);

                  LL_Append(stmtHead,stmtTail,next,stmt);
                } break;
                case COM_StmtType_ASSIGN_VALUE: {
                  COM_Stmt* stmt = PushStruct<COM_Stmt>(out);
                  stmt->type = COM_StmtType_ASSIGN_VALUE;
                  stmt->asAssignValue.lhs = unitName + node->asAssignValue.lhs;
                  stmt->asAssignValue.rhs = stmt->asAssignValue.rhs;

                  LL_Append(stmtHead,stmtTail,next,stmt);
                } break;
                case COM_StmtType_ASSIGN_EXPR: {
                  COM_Stmt* stmt = PushStruct<COM_Stmt>(out);
                  stmt->type = COM_StmtType_ASSIGN_EXPR;
                  stmt->asAssignExpr.lhs = unitName + node->asAssignExpr.lhs;
                  stmt->asAssignExpr.expr = SYM_Replace(node->asAssignExpr.expr,paramToArg);

                  LL_Append(stmtHead,stmtTail,next,stmt);
                } break;
                case COM_StmtType_ADDR_GEN:{
                  // Need to propagate usedOn Info ==============================================
                  for(int i = 0; i < func->params.size; i++){
                    COM_FuncParam p = func->params[i];

                    SP_Node* arg = &SP_Node_Nil;
                    if(i < args.size){
                      arg = args[i];
                    }

                    SP_NodeList flattened = SP_Flatten(arg,temp);
                    for(SP_NodeNode* node = flattened.head; node; node = node->next){
                      SP_Node* n = node->node;
                
                      if(n->type == SP_Type_VAR){
                        String name = n->token.val;
                        for(COM_FuncParam& param : params){
                          if(param.name == name){
                            param.usedOnLoopExpressions   = p.usedOnLoopExpressions;
                            param.usedOnExtraComputations = p.usedOnExtraComputations;
                          }
                        }
                      }
                    }
                  }

                  // Compute true loops =========================================================
                  int trueLoopSize = forLoops.size + node->asAddr.accessLoops.size;
                  Array<AddressGenForDef> trueLoops = PushArray<AddressGenForDef>(out,trueLoopSize);
                  int index = 0;
                  for(int i = 0; i < forLoops.size; i++){
                    trueLoops[index++] = forLoops[i];
                  }
                  for(int i = 0; i < node->asAddr.accessLoops.size; i++){
                    trueLoops[index].startSym = SYM_Replace(node->asAddr.accessLoops[i].startSym,paramToArg);
                    trueLoops[index].endSym = SYM_Replace(node->asAddr.accessLoops[i].endSym,paramToArg);
                    // TODO: Need to check what happens in here (var collision and stuff)
                    trueLoops[index].loopVariable = node->asAddr.accessLoops[i].loopVariable;
                    index += 1;
                  }

                  SYM_Expr trueExpr = SYM_Replace(node->asAddr.accessExpr,paramToArg);
                  AddressAccess* access = CompileAddressGen(trueLoops,trueExpr);

                  COM_Stmt* stmt = PushStruct<COM_Stmt>(out);
                  stmt->type = COM_StmtType_ADDR_GEN;
                  stmt->asAddr.unitName = unitName + node->asAddr.unitName;
                  stmt->asAddr.addrVarName = node->asAddr.addrVarName;
                  stmt->asAddr.maxMemoryBitSize = node->asAddr.maxMemoryBitSize;
                  stmt->asAddr.access.access = access;
                  stmt->asAddr.access.dir = node->asAddr.access.dir;
                  stmt->asAddr.access.port = node->asAddr.access.port;
                  stmt->asAddr.access.inst = node->asAddr.access.inst;

                  stmt->asAddr.accessExpr = node->asAddr.accessExpr;
                  stmt->asAddr.accessLoops = trueLoops;

                  LL_Append(stmtHead,stmtTail,next,stmt);
                } break;
                case COM_StmtType_MEM_COPY:{
                  COM_Stmt* stmt = PushStruct<COM_Stmt>(out);
                  stmt->type = COM_StmtType_MEM_COPY;

                  if(isMerge){
                    stmt->asMem.unitAddressName = node->asMem.unitAddressName;
                  } else {
                    stmt->asMem.unitAddressName = PushString(out,"%.*s_%.*s",UN(unitName),UN(node->asMem.unitAddressName));
                  }

                  int addrIndex = -1;
                  for(int i = 0; i < func->params.size; i++){
                    COM_FuncParam p = func->params[i];
                    if(p.name == node->asMem.addrVarName){
                      addrIndex = i;
                      break;
                    }
                  }
                  Assert(addrIndex != -1 && "This cannot fail, means that stmt data is not synced with func data");

                  SP_Node* arg = args[addrIndex];
                  SYM_Expr expr = COM_SymbolicFromExpressionOrNil(env,arg);
            
                  stmt->asMem.addrVarName = SYM_Repr(expr,out);
                  stmt->asMem.sizeExpr = SYM_Replace(node->asMem.sizeExpr,paramToArg);
                  stmt->asMem.dir = node->asMem.dir;
                  LL_Append(stmtHead,stmtTail,next,stmt);
                } break;
              }
              }
            }

            // Handle state ===============================================================
            if(!stmt && isState && rhsEnt.type == COM_EntType_VAR_WITH_STATE){
              String name = lhsNode->token.val;

              COM_StructElem* elem = structElems->PushElem();
              elem->typeName = "iptr";
              elem->name = PushString(out,name);

              // TODO: Need to unpack the rhs as well.
              stmt = PushStruct<COM_Stmt>(out);
              stmt->type = COM_StmtType_ASSIGN_VALUE;
              stmt->asAssignValue.lhs = name;
              stmt->asAssignValue.rhs = rhsEnt.name + rhsEnt.wireOrStateName;
            }

            if(!stmt && isState && rhsEnt.type == COM_EntType_STATE_ACCESS){
              String name = lhsNode->token.val;

              COM_StructElem* elem = structElems->PushElem();
              elem->typeName = "iptr";
              elem->name = PushString(out,name);

              COM_Stmt* foundStmt = 0;
              for(COM_Stmt* stmt = rhsEnt.func->stmts; stmt; stmt = stmt->next){
                if(stmt->asAssignValue.lhs.node->name == rhsEnt.wireOrStateName){
                  foundStmt = stmt;
                  break;
                }
              }

              if(!foundStmt){
                // TODO: Better error reporting
                COM_ReportError(env,"Did not find name on state structure",rhsNode);
              }


              if(foundStmt){
                // TODO: Need to unpack the rhs as well.
                stmt = PushStruct<COM_Stmt>(out);
                stmt->type = foundStmt->type;

                if(stmt->type == COM_StmtType_ASSIGN_VALUE){
                  stmt->asAssignValue.lhs = name;
                  stmt->asAssignValue.rhs = rhsEnt.name + foundStmt->asAssignValue.rhs;
                }
                if(stmt->type == COM_StmtType_ASSIGN_EXPR){
                  stmt->asAssignExpr.lhs = name;
                  stmt->asAssignExpr.expr = foundStmt->asAssignExpr.expr;
                }
              }
            }

            if(!stmt && isState && !IsNil(rhsExpr)){
              String name = lhsNode->token.val;
              SYM_Expr asExpr = rhsExpr;

              COM_StructElem* elem = structElems->PushElem();
              elem->typeName = "iptr";
              elem->name = PushString(out,name);

              stmt = PushStruct<COM_Stmt>(out);
              stmt->type = COM_StmtType_ASSIGN_EXPR;
              stmt->asAssignExpr.lhs = name;
              stmt->asAssignExpr.expr = asExpr;
            }

            // The equivalent to function call for state ==================================
            if(!stmt && isState && rhsEnt.type == COM_EntType_FUNCTION){
              if(rhsEnt.func->type != COM_FunctionType_STATE){
                COM_ReportError(env,"Function is not state type");
              }

              String name = lhsNode->token.val;
              COM_Function* func = rhsEnt.func;

              ignore = 1;

              for(COM_Struct structDef : func->structs){
                COM_Struct* alreadyExists = 0;
                for(SingleLink<COM_Struct>* ptr = structList->head; ptr; ptr = ptr->next){
                  COM_Struct* elem = &ptr->elem;
                  if(elem->name == structDef.name){
                    alreadyExists = elem;
                  }
                }

                if(!alreadyExists){
                  COM_Struct* newStruct = structList->PushElem();
                  *newStruct = structDef;
                }
              }

              for(COM_Stmt* s = func->stmts; s; s = s->next){
                stmt = PushStruct<COM_Stmt>(out);
                stmt->type = s->type;

                if(stmt->type == COM_StmtType_ASSIGN_VALUE){
                  stmt->asAssignValue.lhs = name + s->asAssignValue.lhs;
                  stmt->asAssignValue.rhs = rhsEnt.name + s->asAssignValue.rhs;
                }
                if(stmt->type == COM_StmtType_ASSIGN_EXPR){
                  stmt->asAssignExpr.lhs = name + s->asAssignExpr.lhs;
                  stmt->asAssignExpr.expr = s->asAssignExpr.expr;
                }

                LL_Append(stmtHead,stmtTail,next,stmt);
              }
          
              COM_StructElem* elem = structElems->PushElem();
              elem->typeName = PushString(out,"%.*s_%.*s_Struct",UN(rhsEnt.decl->name),UN(func->name));
              elem->name = PushString(out,name);
            }

            if(!stmt && isState && lhsNode->type != SP_Type_VAR){
              COM_ReportError(env,"LHS of state function must be a simple name",lhsNode);
            }

            if(!stmt && !ignore && isState){
              COM_ReportError(env,"RHS of state function must be a state wire or a state struct",rhsNode);
            }

            // Handle mem =================================================================
            if(!stmt && isMem && (lhsEnt.leftoverRange || rhsEnt.leftoverRange)){
              if(lhsEnt.type != COM_EntType_MODULE_UNIT &&
                 rhsEnt.type != COM_EntType_MODULE_UNIT){
                COM_ReportError(env,"Either lhs or rhs needs to be a unit",topNode);
                ignore = 1;
              }
              if(forLoops.size > 1){
                COM_ReportError(env,"We do not support more than one loop for memory transfers",topNode);
                ignore = 1;
              }

              SYM_Expr expr = SYM_1;
              if(forLoops.size == 1){
                SYM_Expr start = forLoops[0].startSym;
                SYM_Expr end = forLoops[0].endSym;

                expr = end - start;
              }

              String unitName = {};
              String addrName = {};
              Direction dir = {};
              if(lhsEnt.type == COM_EntType_MODULE_UNIT){
                dir = Direction_READ;
                unitName = PushString(out,"%.*s_addr",UN(lhsEnt.name));
                addrName = rhsEnt.name;
              }
              if(rhsEnt.type == COM_EntType_MODULE_UNIT){
                dir = Direction_WRITE;
                unitName = PushString(out,"%.*s_addr",UN(rhsEnt.name));
                addrName = lhsEnt.name;
              }

              stmt = PushStruct<COM_Stmt>(out);
              stmt->type = COM_StmtType_MEM_COPY;
              stmt->asMem.unitAddressName = unitName;
              stmt->asMem.addrVarName = addrName;
              stmt->asMem.sizeExpr = expr;
              stmt->asMem.dir = dir;
            }

            if(!stmt && !ignore && isMem){
              COM_ReportError(env,"Memory operations need a range like expression X[a] = y or x = Y[a]",rhsNode);
            }

            // Handle config ==============================================================
            if(!stmt && isConfig && lhsEnt.type == COM_EntType_VAR_WITH_CONFIG){
              SYM_Expr expr = COM_SymbolicFromExpressionOrNil(env,rhsNode);

              stmt = PushStruct<COM_Stmt>(out);
              stmt->type = COM_StmtType_ASSIGN_EXPR;
              stmt->asAssignExpr.lhs = lhsEnt.name + lhsEnt.wireOrStateName;
              stmt->asAssignExpr.expr = expr;
            }

            if(!stmt && isConfig && lhsEnt.type == COM_EntType_MODULE_UNIT){
              bool isRhsExpr = SP_Type_IsExpr(rhsNode->type);

              if(!stmt && rhsEnt.leftoverRange){
                SYM_Expr expr = COM_SymbolicFromExpressionOrNil(env,rhsEnt.leftoverRange);
                AddressAccess* access = CompileAddressGen(forLoops,expr);

                // TODO: Need to set current data based on the unit declaration.
                stmt = PushStruct<COM_Stmt>(out);
                stmt->type = COM_StmtType_ADDR_GEN;
                stmt->asAddr.unitName = lhsEnt.name;
                stmt->asAddr.addrVarName = rhsEnt.name;

                // TODO: Max size does not come from external memory, it must come from one of the address
                //       gen wires.
                stmt->asAddr.maxMemoryBitSize = HW_GetAddrSize(lhsEnt.decl->externalMemory[0],0);
                stmt->asAddr.access.access = access;
                stmt->asAddr.access.dir = Direction_READ;
                stmt->asAddr.access.inst.type = AddressGenType_READ;
                stmt->asAddr.access.inst.loopsSupported = lhsEnt.decl->supportedAddressGen.loopsSupported;

                // TODO: nocheckin: Resolve this
                stmt->asAddr.accessExpr = expr;
                stmt->asAddr.accessLoops = forLoops;
              }

              if(!stmt && lhsEnt.decl->supportedAddressGen.type == AddressGenType_GEN && isRhsExpr){
                SYM_Expr expr = COM_SymbolicFromExpressionOrNil(env,rhsNode);
                AddressAccess* access = CompileAddressGen(forLoops,expr);

                // TODO: Need to set current data based on the unit declaration.
                stmt = PushStruct<COM_Stmt>(out);
                stmt->type = COM_StmtType_ADDR_GEN;
                // TODO: Need to figure this out 
                stmt->asAddr.maxMemoryBitSize = SYM_32;
                stmt->asAddr.unitName = lhsEnt.name;
                stmt->asAddr.addrVarName = {};
                stmt->asAddr.access.access = access;
                stmt->asAddr.access.inst.type = AddressGenType_GEN;
                stmt->asAddr.access.inst.loopsSupported = lhsEnt.decl->supportedAddressGen.loopsSupported;

                // TODO: nocheckin: Resolve this
                stmt->asAddr.accessExpr = expr;
                stmt->asAddr.accessLoops = forLoops;
              }

              if(!stmt){
                COM_ReportError(env,"Unexpected expression",rhsNode);
                ignore = 1;
              }
            }

            if(!stmt && isConfig && lhsEnt.leftoverRange){
              if(rhsEnt.type != COM_EntType_MODULE_UNIT){
                COM_ReportError(env,"Expected an unit on the right side",rhsNode);
                ignore = 1;
              }

              SYM_Expr expr = COM_SymbolicFromExpressionOrNil(env,lhsEnt.leftoverRange);
              AddressAccess* access = CompileAddressGen(forLoops,expr);

              // TODO: Need to set current data based on the unit declaration.
              stmt = PushStruct<COM_Stmt>(out);
              stmt->type = COM_StmtType_ADDR_GEN;
              stmt->asAddr.maxMemoryBitSize = HW_GetAddrSize(rhsEnt.decl->externalMemory[0],0);
              stmt->asAddr.unitName = rhsEnt.name;
              stmt->asAddr.addrVarName = lhsEnt.name;
              stmt->asAddr.access.access = access;
              stmt->asAddr.access.dir = Direction_READ;
              stmt->asAddr.access.inst.type = AddressGenType_READ;
              stmt->asAddr.access.inst.loopsSupported = rhsEnt.decl->supportedAddressGen.loopsSupported;

              // TODO: nocheckin: Resolve this
              stmt->asAddr.accessExpr = expr;
              stmt->asAddr.accessLoops = forLoops;
            }

            if(!stmt && isConfig && COM_Ent_IsWire(lhsEnt.type)){
              SYM_Expr asExpr = COM_SymbolicFromExpressionOrNil(env,rhsNode);

              stmt = PushStruct<COM_Stmt>(out);
              stmt->type = COM_StmtType_ASSIGN_EXPR;
              stmt->asAssignExpr.lhs = lhsEnt.name + lhsEnt.wireOrStateName;
              stmt->asAssignExpr.expr = asExpr;
            }

            if(!stmt && isConfig && lhsEnt.type == COM_EntType_VAR_WITH_VIRTUAL_MEM){
              SYM_Expr expr = COM_SymbolicFromExpressionOrNil(env,rhsNode);
              AddressAccess* access = CompileAddressGen(forLoops,expr);
        
              stmt = PushStruct<COM_Stmt>(out);
              stmt->type = COM_StmtType_ADDR_GEN;
              stmt->asAddr.unitName = lhsEnt.name;
              stmt->asAddr.maxMemoryBitSize = HW_GetAddrSize(lhsEnt.decl->externalMemory[0],0);
              stmt->asAddr.access.access = access;
              stmt->asAddr.access.inst.type = AddressGenType_MEM;
              stmt->asAddr.access.inst.loopsSupported = lhsEnt.decl->supportedAddressGen.loopsSupported;
              stmt->asAddr.access.dir = lhsEnt.dir;
              stmt->asAddr.access.port = lhsEnt.port;
        
              // TODO: nocheckin: Resolve this
              stmt->asAddr.accessExpr = expr;
              stmt->asAddr.accessLoops = forLoops;
            }

            Assert((stmt || ignore) && "Missing some processing");
            if(stmt && !ignore){
              LL_Append(stmtHead,stmtTail,next,stmt);
            }

            // Increment gen dims =========================================================
            didIncrementGen = 0;
            for(int i = index - 1; i >= 0; i--){
              Work* w = works[i];
              if(w->isGenLoop){
                w->genCurrentValue += 1;

                if(w->genCurrentValue >= w->genEnd){
                  w->genCurrentValue = w->genStart;
                  continue;
                } else {
                  didIncrementGen = 1;
                  break;
                }
              }
            }
          } while(didIncrementGen);

        }
      
        continue;
      }
    } // while(queueTail != 0)
  }

  // Handle extra computations ==================================================
  COM_Stmt *extraHead = 0,*extraTail=0;
#if 0
  auto compList = PushList<ConfigComputation>(temp);
  for(COM_CompNode* node = env->compHead; node; node = node->next){
    String funcName = node->funcName;
    Array<SYM_Expr> args = node->args;
    String varName = node->varName;

    //ConfigComputation* comp = compList->PushElem();
    
    //comp->outputName = PushString(out,varName);

    //CEmitter* c = StartCCode(out,temp);

    auto CheckIfUsed = [&](SYM_Expr expr){
      TEMP_REGION(temp,nullptr);
      Array<String> vars = SYM_GetAllVariables(expr,temp);
      for(String var : vars){
        for(COM_FuncParam& param : params){
          if(param.name == var){
            param.usedOnExtraComputations = 1;
          }
        }
      }
    };

    SYM_Expr varValue = SYM_Nil;
    if(funcName == "RangeSize"){
      SYM_Expr trueStart = args[0];
      SYM_Expr trueEnd = args[1];
      SYM_Expr count = args[2];
      SYM_Expr index = args[3];

      CheckIfUsed(trueStart);
      CheckIfUsed(trueEnd);
      CheckIfUsed(count);
      CheckIfUsed(index);
      
      SYM_Expr trueSize = trueEnd - trueStart;
      SYM_Expr mod = trueSize % count;
      SYM_Expr workSize = SYM_FloorDiv(trueSize,count) + (index + SYM_1 <= mod);

      varValue = SYM_Reduce(workSize);
    }
    if(funcName == "RangeLow"){
      SYM_Expr trueStart = args[0];
      SYM_Expr trueEnd = args[1];
      SYM_Expr count = args[2];
      SYM_Expr index = args[3];

      CheckIfUsed(trueStart);
      CheckIfUsed(trueEnd);
      CheckIfUsed(count);
      CheckIfUsed(index);
      
      SYM_Expr trueSize = trueEnd - trueStart;
      SYM_Expr mod = trueSize % count;
      SYM_Expr workSize = SYM_FloorDiv(trueSize,count) + (index + SYM_1 <= mod);
      SYM_Expr firstVal = index * workSize + mod * (mod < (index + SYM_1));

      SYM_Expr final = SYM_Max(firstVal,SYM_0);

      varValue = SYM_Reduce(final);
    }
    if(funcName == "RangeHigh"){
      SYM_Expr trueStart = args[0];
      SYM_Expr trueEnd = args[1];
      SYM_Expr count = args[2];
      SYM_Expr index = args[3];

      CheckIfUsed(trueStart);
      CheckIfUsed(trueEnd);
      CheckIfUsed(count);
      CheckIfUsed(index);
      
      SYM_Expr trueSize = trueEnd - trueStart;
      SYM_Expr mod = trueSize % count;
      SYM_Expr workSize = SYM_FloorDiv(trueSize,count) + (index + SYM_1 <= mod);
      SYM_Expr firstVal = index * workSize + mod * (mod < (index + SYM_1));

      SYM_Expr final = SYM_Max(firstVal,SYM_0);
      SYM_Expr plusSize = final + workSize;

      varValue = SYM_Reduce(plusSize);
    }

    COM_Stmt* stmt = PushStruct<COM_Stmt>(out);
    stmt->type = COM_StmtType_DECLARE;
    stmt->asDeclare.lhsName = PushString(out,varName);
    stmt->asDeclare.expr = varValue;
    
    LL_Append(extraHead,extraTail,next,stmt);
    
    //c->VarDeclare("int",comp->outputName,varValue);

    //comp->cCode = EndCCode(c);
  }
  //Array<ConfigComputation> comp = PushArray(out,compList);
#endif

  // ============================================================================
  if(extraHead){
    extraTail->next = stmtTail;
    stmtHead = extraHead;
  }
  
  // Pack state related data ====================================================
  if(!Empty(structElems)){
    COM_Struct* structDef = structList->PushElem();
    structDef->name = PushString(out,"%.*s_%.*s_Struct",UN(moduleName),UN(funcName));
    structDef->elems = PushArray(out,structElems);
  }

  // Func type ==================================================================
  COM_FunctionType funcType = {};
  if(isState) funcType = COM_FunctionType_STATE;
  if(isConfig) funcType = COM_FunctionType_CONFIG;
  if(isMem) funcType = COM_FunctionType_MEM;

  // Pack into function =========================================================
  COM_FunctionNode* func = PushStruct<COM_FunctionNode>(out);

  if(isInherit){
    func->v = inheritedFunc;
  } else {
    func->v.name = funcName;
    func->v.stmts = stmtHead;
    func->v.type = funcType;
    func->v.params = params;
    func->v.structs = PushArray(out,structList);
    func->v.returnType = isState ? PushString(out,"%.*s_Struct",UN(func->v.name)) : String("void");
    //func->v.extraComputations = comp;
  }
  func->v.debug = debug;
  func->v.sim = sim;
  func->v.mergeDeclarationToActivate = mergeDeclarationToActivate;

  if(env->anyError){
    // TODO: For now we immediatly exit on error
    exit(-1);
  }

  return func;
}

// ======================================
// Compilation

void COM_CompileStatement(COM_Env* env,SP_Node* top,Array<COM_Param> topLevelParams,Arena* out){
  switch(top->type){
  case SP_Type_FOR_LOOP:{
    Token varName = top->token;
    SP_Node* range = top->childs;
    SP_Node* childs = top->childs->next;

    COM_RangeValues constRange = COM_CalculateRange(env,range);

    COM_PushScope(env);

    COM_Ent* ent = COM_PushEnt(env,varName,COM_EntType_GEN_VAR);
    for(int i = constRange.low; i < constRange.high; i++){
      ent->currentValue = i;

      for(SP_Node* ptr = childs; ptr; ptr = ptr->next){
        COM_CompileStatement(env,ptr,topLevelParams,out);
      }
    }
    COM_PopScope(env);
  } break;

  case SP_Type_INPUT_DECL:{
    Token name = top->token;

    COM_Unit* in = COM_PushUnit(&env->graph,name.val,BasicDeclaration::input,env->outArena);
    in->special = env->inputIndex++;

    COM_Ent* ent = COM_PushEnt(env,in,name,COM_EntType_MODULE_UNIT);
  } break;
  case SP_Type_PARAM_DECL:{
    // TODO: This is wrong, we already have normalized params 
    //       in the declaration portion of the code that properly 

    Token paramName = top->token;
    SP_Node* defaultExpr = top->childs;

    COM_Param* override = 0;
    for(COM_Param& p : topLevelParams){
      if(p.name == paramName.val){
        override = &p;
        break;
      }
    }

    COM_Ent* var = COM_PushEnt(env,paramName,COM_EntType_PARAM);
    if(override){
      SYM_EvaluateResult eval = SYM_ConstantEvaluate(override->val);
      var->currentValue = eval.result;

      if(eval.nonConstantValue){
        ENTER_DEBUG();
        COM_ReportError(env,"Error evaluation expression, needs to be constant but it is not");
      }
    } else {
      COM_ConstantResult valuation = COM_ComputeConstantValue(env,defaultExpr);

      if(valuation.anyError){
        COM_ReportError(env,"Error evaluation expression, needs to be constant but it is not",defaultExpr);
      }
            
      var->currentValue = valuation.value;
    }
  } break;
      
  case SP_Type_VAR_DECL:{
    TEMP_REGION(temp,out);

    String typeName = top->token.val;

    ArenaList<DECL_Param>* paramList = PushList<DECL_Param>(temp);
    Array<DECL_Param> params = {};
    FUDeclaration* decl = nullptr;

    // TODO: Need to take another look at this.
    //       We can solve parameters correctly now.
    {
      DECL_Param* param = paramList->PushElem();
      param->name = "DELAY_W";
      param->val = SYM_DelayW;
    }
    if(0){
      DECL_Param* param = paramList->PushElem();
      param->name = "ADDR_W";
      param->val = SYM_AddrW;
    }
    {
      DECL_Param* param = paramList->PushElem();
      param->name = "DATA_W";
      param->val = SYM_DataW;
    }
    {
      DECL_Param* param = paramList->PushElem();
      param->name = "LEN_W";
      param->val = SYM_LenW;
    }
    {
      DECL_Param* param = paramList->PushElem();
      param->name = "AXI_DATA_W";
      param->val = SYM_AxiDataW;
    }
    {
      DECL_Param* param = paramList->PushElem();
      param->name = "AXI_ADDR_W";
      param->val = SYM_AxiAddrW;
    }

    // First find a way of representing this info in the entity.
    // Then work from there.
    COM_ArrayInfo *arrayHead = 0,*arrayTail = 0;
    int arrayCount = 0;
      
    for(SP_Node* child = top->childs; child; child = child->next){
      bool modDebug = 0;
      bool modStatic = 0;
      bool modShare = 0;
      int shareIndex = 0;
        
      bool handled = 1;

      for(SP_Node *current = child,*next = 0; current; current = next,next = 0){
        switch(current->type){
        case SP_Type_MODIFIER_DEBUG:{
          modDebug = 1;
        } break;
        case SP_Type_MODIFIER_STATIC:{
          modStatic = 1;
        } break;
        case SP_Type_MODIFIER_SHARE:{
          modShare = 1;
          shareIndex = env->shareIndex++; 
        } break;
        case SP_Type_PARAM:{
          Token paramName = current->token;
          SP_Node* expr = current->childs;

          COM_ConstantResult valuation = COM_ComputeConstantValue(env,expr);

          if(valuation.anyError){
            COM_ReportError(env,"Error evaluation expression, needs to be constant but it is not",expr);
          }

          DECL_Param* val = paramList->PushElem();
          val->name = paramName.val;
          val->val = SYM_Lit(valuation.value);
        } break;
        case SP_Type_VAR_DECL:{
          Token name = current->token;

          if(params.size == 0 && !Empty(paramList)){
            params = PushArray(temp,paramList);
          }

          if(!decl){
            decl = DECL_GetType(typeName,params);
          }

          if(arrayCount > 0){
            Array<int> size = PushArray<int>(temp,arrayCount);
            int i = 0;
            for(COM_ArrayInfo* ptr = arrayHead; ptr; ptr = ptr->next,i++){
              size[i] = ptr->size;
            }
            
            Array<int> index = PushArray<int>(temp,arrayCount);

            for(; DIM_IsValid(index,size); DIM_IncrementInPlace(index,{},size)){
              auto b = StartString(temp);

              b->PushString(name.val);
                
              for(int i : index){
                b->PushString("_%d",i);
              }

              String name = PushString(out,b);
              COM_Unit* unit = COM_PushUnit(&env->graph,name,decl,env->outArena);
              unit->debug = modDebug;
              unit->isShared = modShare;
              unit->isStatic = modStatic;
              unit->sharedIndex = shareIndex;

              COM_Ent* ent = COM_PushEnt(env,unit,COM_EntType_MODULE_UNIT);
            }

            COM_Ent* var = COM_PushEnt(env,name,COM_EntType_MODULE_UNIT_ARRAY);
            var->array = arrayHead;
          } else {
            COM_Unit* unit = COM_PushUnit(&env->graph,name.val,decl,env->outArena);
            unit->debug = modDebug;
            unit->isShared = modShare;
            unit->isStatic = modStatic;
            unit->sharedIndex = shareIndex;

            COM_PushEnt(env,unit,name,COM_EntType_MODULE_UNIT);
          }
        } break;

        case SP_Type_ARRAY_ACCESS:{
          SP_Node* decl = current->childs;
          SP_Node* expr = SP_GetRangeExpression(current);
            
          COM_ConstantResult size = COM_ComputeConstantValue(env,expr);

          if(size.nonConstant){
            COM_ReportError(env,"Array expressions need constant size",current);
          }
            
          COM_ArrayInfo* info = PushStruct<COM_ArrayInfo>(env->outArena);
          info->size = size.value;

          next = decl;
          LL_Push(arrayHead,arrayTail,next,info);
          arrayCount += 1;
        } break;

        default: handled = 0; break;
        }

        Assert(handled);
      }
    }
  } break;
  case SP_Type_CONNECTION:{
    TEMP_REGION(temp,out);
      
    SP_Node* lhsVarGroup = top->childs;
    SP_Node* rhsVarGroup = lhsVarGroup->next;

    // Add output unit if found on rhs side. Lhs is always a error so no need to check =
    if(!env->outputUnit){
      SP_NodeList flatten = SP_Flatten(rhsVarGroup,temp);
        
      for(SP_NodeNode* ptr = flatten.head; ptr; ptr = ptr->next){
        SP_Node* node = ptr->node;

        if(node->type == SP_Type_VAR && node->token.val == "out"){
          String name = "out";

          COM_Unit* unit = COM_PushUnit(&env->graph,name,BasicDeclaration::output,env->outArena);
          COM_Ent* var = COM_PushEnt(env,unit,node->token,COM_EntType_MODULE_UNIT);
           
          env->outputUnit = unit;
          break;
        }
      }
    }

    COM_ConnectInfoList lhsList = COM_UnpackVarGroup(env,lhsVarGroup,temp);
    COM_ConnectInfoList rhsList = COM_UnpackVarGroup(env,rhsVarGroup,temp);

    int lhsSize = lhsList.size;
    int rhsSize = rhsList.size;

    int broadcastLhs = (lhsSize == 1 && rhsSize != 1);
    int broadcastRhs = (lhsSize != 1 && rhsSize == 1);

    if(!(lhsSize == rhsSize || broadcastLhs || broadcastRhs)){
      COM_ReportError(env,SF("Missmatch in connection sizes, lhs is: %d, rhs is: %d",lhsSize,rhsSize),top);
    }

    COM_ConnectInfo* lhs = lhsList.head;
    COM_ConnectInfo* rhs = rhsList.head;

    while(lhs && rhs){
      COM_Connect(env,lhs->ent,lhs->port,rhs->ent,rhs->port,lhs->delay);

      if(broadcastLhs){
        rhs = rhs->next;
      } else if(broadcastRhs){
        lhs = lhs->next;
      } else {
        rhs = rhs->next;
        lhs = lhs->next;
      }
    }
  } break;

  case SP_Type_EQUALITY:{
    SP_Node* lhsVarGroup = top->childs;
    SP_Node* lhsVar = lhsVarGroup->childs;

    SP_Node* rhsExpr = lhsVarGroup->next;

    if(lhsVarGroup->type != SP_Type_VAR_GROUP || !lhsVar || lhsVar->type != SP_Type_VAR){
      COM_ReportError(env,"LHS of assignment can only contain a var without any access modifiers",lhsVarGroup);
    }

    if(rhsExpr->type == SP_Type_FUNC_CALL){
      // No error
    } else if(!rhsExpr || !SP_Type_IsExpr(rhsExpr->type)){
      COM_ReportError(env,"RHS of assignment must be an expression",rhsExpr);
    }
      
    COM_EntPort exprInst = COM_InstantiateExpression(env,rhsExpr,out);
    COM_Ent* lhs = COM_PushEnt(env,lhsVar->token,COM_EntType_MODULE_UNIT);
    lhs->unit = exprInst.ent.unit;
    lhs->decl = exprInst.ent.unit->decl;
  } break;

  case SP_Type_FUNC_STATE:
  case SP_Type_FUNC_MEM:
  case SP_Type_FUNC_CONFIG:{
    COM_FunctionNode* func = COM_CompileFunction(env,top,env->moduleName,false,out);
    LL_Append(env->funcHead,env->funcTail,next,func);
  } break;

  default: NOT_IMPLEMENTED();
  };
}

COM_Module COM_InstantiateModule(SP_Node* moduleDef,String serializedName,Array<COM_Param> topLevelParams,Arena* out){
  TEMP_REGION(temp,out);

  Assert(moduleDef->type = SP_Type_MODULE_DECL);

  if(COM_DEBUG_PRINT){
    String repr = SP_Repr(moduleDef,temp);
    printf("%.*s\n",UN(repr));
  }
  
  DEBUG_TOP(serializedName);

  FREE_ARENA(envArena);
  COM_Env envInst = {};
  COM_Env* env = &envInst;
  env->outArena = out;
  env->arena = envArena;
  env->errorArena = envArena;
  env->moduleName = serializedName;

  int inputIndex = 0;
  for(SP_Node* ptr = moduleDef->childs; ptr; ptr = ptr->next){
    COM_CompileStatement(env,ptr,topLevelParams,out);
  }

  if(env->anyError){
    printf("Error on instantiate, terminating\n");
    exit(-1);
  }

  // Update id ==================================================================
  int id = 0;
  for(COM_Unit* ptr = env->graph.units.head; ptr; ptr = ptr->next){
    ptr->id = id++;
  }

  // Update number inputs
  for(COM_Edge* edge = env->graph.edges.head; edge; edge = edge->next){
    COM_Unit* in = edge->in;
    if(DECL_HasVariableInputs(edge->in->decl)){
      in->numberInputs = MAX(in->numberInputs,edge->inPort + 1);
    } else {
      in->numberInputs = in->decl->inputs.size;
    }
  }

  // Pack =======================================================================
  COM_Module mod = {}; 
  mod.name = PushString(out,serializedName);
  mod.graph = env->graph;
  mod.funcs = env->funcHead;
  
  return mod;
}

// ====================================== 
// Env

COM_Ent* COM_PushEnt(COM_Env* env,COM_Unit* unit,Token nameToken,COM_EntType type){
  COM_Ent* ent = COM_PushEnt(env,nameToken,type);
  ent->unit = unit;
  ent->decl = unit->decl;
  ent->name = unit->name;
  return ent;
}

COM_Ent* COM_PushEnt(COM_Env* env,COM_Unit* unit,COM_EntType type){
  COM_Ent* ent = COM_PushEnt(env,unit->name,type);
  ent->unit = unit;
  ent->decl = unit->decl;
  ent->name = unit->name;
  return ent;
}

COM_Ent* COM_PushEnt(COM_Env* env,String name,COM_EntType type){
  for(COM_EntNode* ptr = env->entHead; ptr; ptr = ptr->next){
    if(ptr->v.name == name){
      return &ptr->v;
    }
  }

  COM_EntNode* res = 0;
  if(env->entFreeList){
    res = env->entFreeList;
    LL_PopFrontNoTail(env->entFreeList,next);
    *res = {};
  } else {
    res = PushStruct<COM_EntNode>(env->arena);
  }
  
  res->v = COM_Ent_Nil;
  res->v.name = name;
  res->v.type = type;
  res->v.scope = env->scope;

  LL_Append(env->entHead,env->entTail,next,res);

  if(COM_DEBUG_PRINT) printf("Added entity: %.*s\n",UN(name));

  // TODO: Error report on trying to insert out.

  return &res->v;
}

COM_Ent* COM_PushEnt(COM_Env* env,Token token,COM_EntType type){
  String name = token.val;

  COM_Ent* ent = COM_PushEnt(env,name,type);
  ent->token = token;

  return ent;
}

COM_Ent COM_GetEnt(COM_Env* env,String name,bool canFail){
  for(COM_EntNode* ptr = env->entHead; ptr; ptr = ptr->next){
    if(ptr->v.name == name){
      return ptr->v;
    }
  }

  if(!canFail){
    printf("Did not find entity named: %.*s\n",UN(name));
  }

  return COM_Ent_Nil;
}

COM_Ent COM_GetEnt(COM_Env* env,Token name,bool canFail){
  COM_Ent res = COM_GetEnt(env,name.val,true);

  if(IsNil(res) && !canFail){
    COM_ReportError(env,"Did not find entity named",name);
  }
  
  return res;
}

COM_Ent* COM_GetExistingEnt(COM_Env* env,String name){
  for(COM_EntNode* ptr = env->entHead; ptr; ptr = ptr->next){
    if(ptr->v.name == name){
      return &ptr->v;
    }
  }

  return &COM_Ent_Nil;
}

COM_Ent COM_ArrayAccess(COM_Env* env,COM_Ent array,int index){
  if(index >= array.array->size){
    COM_ReportError(env,"Array bounds error on array access",{});
    return COM_Ent_Nil;
  }
          
  String name = PushString(env->outArena,"%.*s_%d",UN(array.name),index);

  COM_ArrayInfo* next = array.array->next;

  COM_Ent res = array;
  res.name = name;
  res.array = next;

  if(!next){
    res = COM_GetEnt(env,name,false);
  }

  return res;
}

void COM_PushScope(COM_Env* env){
  env->scope += 1;
}

void COM_PopScope(COM_Env* env){
  env->scope -= 1;
  if(env->scope < 0){
    Assert(false && "Too many pop scopes");
  }

  COM_EntNode* next = 0;
  COM_EntNode* prev = 0;
  for(COM_EntNode* ptr = env->entHead; ptr; ptr = next){
    next = ptr->next;

    if(ptr->v.scope > env->scope){
      LL_Remove(env->entHead,env->entTail,next,prev,ptr);
      LL_PushNoTail(env->entFreeList,next,ptr);
    } else {
      prev = ptr;
    }
  }
}

// ======================================
// Env Connections

void COM_Connect(COM_Env* env,COM_Ent out,int outPort,COM_Ent in,int inPort,int delay){
  FUDeclaration* outDecl = out.decl;
  FUDeclaration* inDecl = in.decl;

  if(!(IsNil(outDecl) || IsNil(inDecl))){
    int outPortCount = outDecl->outputs.size;
    int inPortCount = inDecl->inputs.size;
          
    // TODO: We can also show the offending expression since we could get the node representation
    if(outPort >= outPortCount && outDecl != BasicDeclaration::input){
      COM_ReportError(env,SF("Unit does not contain port index: %d",outPort),out.token);
    }
    // TODO: We can also show the offending expression since we could get the node representation
    if(inPort >= inPortCount && inDecl != BasicDeclaration::output){
      COM_ReportError(env,SF("Unit does not contain port index: %d",inPort),in.token);
    }

    COM_Edge* con = PushStruct<COM_Edge>(env->outArena);
    con->out = out.unit;
    con->outPort = outPort;
    con->in = in.unit;
    con->inPort = inPort;
    con->delay = delay;

    LL_Append(env->graph.edges.head,env->graph.edges.tail,next,con);
  }
}

// ======================================
// Env error reporting

void COM_ReportError(COM_Env* env,String msg){
  printf("%.*s\n",UN(msg));
  env->anyError = 1;
  ENTER_DEBUG();
}

void COM_ReportError(COM_Env* env,String msg,SP_Node* top){
  // TODO: Need to figure out all the text that the top node "encodes" and do a proper error report
  printf("%.*s\n",UN(msg));
  env->anyError = 1;
  ENTER_DEBUG();
}

void COM_ReportError(COM_Env* env,String msg,Token token){
  printf("%.*s: %.*s\n",UN(msg),UN(token.val));
  env->anyError = 1;
  ENTER_DEBUG();
}

// ======================================
// Repr

String COM_Repr(COM_Edge* top,Arena* out){
  String res = PushString(out,"%.*s:%d -> %.*s:%d",UN(top->out->name),top->outPort,UN(top->in->name),top->inPort);
  return res;
}

void COM_DebugRepr(COM_Unit* top){
  printf("%.*s\n",UN(top->name));
}

void COM_DebugRepr(COM_Edge* top){
  TEMP_REGION(temp,nullptr);
  String repr = COM_Repr(top,temp);
  printf("%.*s\n",UN(repr));
}

String COM_DebugPushDotGraph(String name,COM_Unit* units,COM_Edge* edges,Arena* out,COM_ReprFunction Repr){
  TEMP_REGION(temp,out);

  auto l = PushList<DOT_Info>(temp);
  for(COM_Unit* ptr = units; ptr; ptr = ptr->next){
    DOT_Info* info = l->PushElem();
    *info = Repr(ptr,nullptr,out);
    if(Empty(info->identifier)) info->identifier = PushString(out,"%p",ptr);
    if(Empty(info->content))    info->content = PushString(out,"%.*s_%d",UN(ptr->name),ptr->id);
  }
  for(COM_Edge* con = edges; con; con = con->next){
    DOT_Info* info = l->PushElem();
    *info = Repr(nullptr,con,out);
    if(Empty(info->firstNode))  info->firstNode  = PushString(out,"%p",con->out);
    if(Empty(info->secondNode)) info->secondNode = PushString(out,"%p",con->in);
    if(Empty(info->content))    info->content = PushString(out,"%d -> %d",con->outPort,con->inPort);
  }

  DOT_Graph content = {};
  content.graphLabel = name;
  content.content = PushArray(temp,l);

  String result = GenerateDotGraph(content,out);
  return result;
}

void COM_DebugOutputDotGraph(String filepath,String name,COM_Unit* units,COM_Edge* edges,COM_ReprFunction repr){
  TEMP_REGION(temp,nullptr);
  String content = COM_DebugPushDotGraph(name,units,edges,temp,repr);

  String filePath = DEBUG_GetDebugRegionFilepath(filepath,temp);
  OutputContentToFile(filePath,content);
}

// ======================================
// Graph helpers

COM_Unit* COM_GetInputUnit(COM_Graph graph,int index){
  for(COM_Unit* ptr = graph.units.head; ptr; ptr = ptr->next){
    if(ptr->decl == BasicDeclaration::input && ptr->special == index){
      return ptr;
    }
  }
  return &COM_Unit_Nil;
}

COM_Unit* COM_GetOutputUnit(COM_Graph graph){
  for(COM_Unit* ptr = graph.units.head; ptr; ptr = ptr->next){
    if(ptr->decl == BasicDeclaration::output){
      return ptr;
    }
  }
  return &COM_Unit_Nil;
}

COM_Unit* COM_PushUnit(COM_Graph* graph,String name,FUDeclaration* decl,Arena* out){
  COM_Unit* unit = 0;

  if(graph->freeUnits){
    unit = graph->freeUnits;
    LL_PopFrontNoTail(graph->freeUnits,next);
    *unit = {};
  } else {
    unit = PushStruct<COM_Unit>(out);
  }

  unit->name = PushString(out,name);
  unit->decl = decl;
  unit->numberInputs = decl->inputs.size;

  DLL_Append(graph->units.head,graph->units.tail,next,prev,unit);
  return unit;
}

COM_Edge* COM_PushEdge(COM_Graph* graph,Arena* out){
  COM_Edge* edge = 0;

  if(graph->freeEdges){
    edge = graph->freeEdges;
    LL_PopFrontNoTail(graph->freeEdges,next);
    *edge = {};
  } else {
    edge = PushStruct<COM_Edge>(out);
  }

  LL_Append(graph->edges.head,graph->edges.tail,next,edge);
  return edge;
}

COM_Edge* COM_InsertMiddle(COM_Graph* graph,COM_Edge* edge,COM_Unit* toInsert,int inPort,int outPort,Arena* out){
  COM_Unit* savedIn = edge->in;
  int savedInPort = edge->inPort;

  edge->in = toInsert;
  edge->inPort = inPort;

  COM_Edge* newEdge = COM_PushEdge(graph,out);
  newEdge->out = toInsert;
  newEdge->outPort = outPort;
  newEdge->in = savedIn;
  newEdge->inPort = savedInPort;

  return newEdge;
}

void COM_ClearGeneralPtr(COM_Unit* units){
  for(COM_Unit* ptr = units; ptr; ptr = ptr->next){
    ptr->general = 0;
  }
}

void COM_ClearGeneralPtr(COM_Edge* edges){
  for(COM_Edge* ptr = edges; ptr; ptr = ptr->next){
    ptr->general = 0;
  }
}

// ======================================
// Graph algorithms

COM_UnitNodeList COM_CalculateDAGOrder(COM_Graph graph,Arena* outArena){
  TEMP_REGION(temp,outArena);

  COM_Unit* units = graph.units.head;
  COM_Edge* edges = graph.edges.head;

  COM_DebugOutputDotGraph("BeforeDAG.dot","BeforeDAGCalc",units,edges,COM_DefaultReprFunction);

  bool debug = 0;

  int MARK_NIL    = 0;
  int MARK_TEMP   = 1;
  int MARK_PERM   = 2;
  int MARK_RETURN = 3;
  
  struct DAG_Data{
    int mark;
    int order;
  };

  for(COM_Unit* ptr = units; ptr; ptr = ptr->next){
    DAG_Data* data = PushStruct<DAG_Data>(temp);
    data->order = -1;
    ptr->general = (void*) data;
  }

  struct Work{
    Work* next;
    Work* prev;
    Work* parent;
    COM_Unit* unit;
    int level;
    bool isReturn;
  };

  // Depth first approach (starting from sources until reaching sinks) ==========
  COM_UnitNode* nodeHead = 0;
  COM_UnitNode* nodeTail = 0;
  int count = 0;

  bool error = 0;
  for(COM_Unit* unit = units; unit; unit = unit->next){
    DAG_Data* unitData = (DAG_Data*) unit->general;
    
    if(unitData->mark == MARK_PERM){
      continue;
    }

    Work* head = 0;
    Work* tail = 0;

    Work top = {};
    top.unit = unit;
    DLL_Append(head,tail,next,prev,&top);
    
    while(tail){
      Work* w = tail;
      DLL_Remove(head,tail,next,prev,w);

      COM_Unit* u = w->unit;
      DAG_Data* d = (DAG_Data*) u->general;

      if(debug) printf("[%d] Processing: %.*s\n",w->level,UN(u->name));

      if(w->isReturn){
        if(debug) printf("[%d] Setting perm mark: %.*s\n",w->level,UN(u->name));

        d->mark = MARK_PERM;
        
        COM_UnitNode* node = PushStruct<COM_UnitNode>(outArena);
        node->v = u;
        LL_Push(nodeHead,nodeTail,next,node);
        count += 1;
      } else {
        if(d->mark == MARK_PERM){
          continue;
        }
        if(d->mark == MARK_TEMP){
          if(DECL_IsSink(u->decl)){
            d->mark = MARK_PERM;

            COM_UnitNode* node = PushStruct<COM_UnitNode>(outArena);
            node->v = u;
            LL_Append(nodeHead,nodeTail,next,node);
            count += 1;

            continue;
          } else {
            error = 1;

            printf("Graph is not a DAG, the loop is:\n");
            for(Work* p = w; p; p = p->parent){
              printf("%.*s\n",UN(p->unit->name));
            }

            ENTER_DEBUG();
            break;
          }
        }

        if(debug) printf("[%d] Setting temp mark: %.*s\n",w->level,UN(u->name));
        d->mark = MARK_TEMP;

        Work* ret = PushStruct<Work>(temp);
        ret->unit = u;
        ret->isReturn = 1;
        ret->parent = w->parent;
        ret->level = w->level;

        DLL_Append(head,tail,next,prev,ret);

        for(COM_Edge* edge = edges; edge; edge = edge->next){
          if(edge->out == u){
            Work* node = PushStruct<Work>(temp);
            node->parent = w;
            node->unit = edge->in;
            node->level = w->level + 1;
            DLL_Append(head,tail,next,prev,node);

            if(debug) printf("[%d] Gonna visit: %.*s\n",w->level,UN(edge->in->name));
          }
        }
      }
    }
  }

  // Generate debug info ========================================================
  {
    int count = 0;
    for(COM_UnitNode* node = nodeHead; node; count++,node = node->next){
      COM_Unit* ptr = node->v;
      DAG_Data* data = (DAG_Data*) ptr->general;
      
      data->order = count;
    }

    auto Repr = [](COM_Unit* unit,COM_Edge* edge,Arena* out) -> DOT_Info{
      DOT_Info res = {};
      if(unit){
        DAG_Data* data = (DAG_Data*) unit->general;
        res.content = PushString(out,"%.*s (%d)",UN(unit->name),data->order);
      }

      return res;
    };

    COM_DebugOutputDotGraph("DAG.dot","DAG",units,edges,Repr);
  }
  
  for(COM_Unit* ptr = units; ptr; ptr = ptr->next){
    DAG_Data* data = (DAG_Data*) ptr->general;
    Assert(data->mark != MARK_NIL);
    ptr->general = 0;
  }

  COM_UnitNodeList res = {};
  res.head = nodeHead;
  res.tail = nodeTail;
  res.count = count;

  return res;
}

COM_DelayResult COM_CalculateDelay(COM_Graph graph,COM_UnitNodeList order,Arena* outArena){
  TEMP_REGION(temp,outArena);

  /* NOTE: How does this work?

    We start by calculating things using global latency. How many cycles it takes for valid data to reach a certain Port.
    We iterate nodes, taking the global latency at the input of the node port and then adding the node latency to calculate the output latency. We then push that latency to the nodes further down, taking into account edge delays.
    When a node contains multiple inputs we calculate the maximum and slow down the fastest path by adding a extra delay associated to the input port of the node. (If a node contains a global latency input of 5 and another global latency input of 4 then we need to slow down the input of 4 by 1 extra cycle in order for things to line up).
    This extra delay is for inputs but we also have an extra delay for outputs in order to help support path based delays (where we use the information of which output port depends on which input port in order to improve timing). 

    Regardless, after running this step, the extra delays on the inputs and on the outputs can be combined into a single edge delay. This edge delay is the amount of cycles that we need to slow down the edge in order for data to align correctly. 
    At this point, the work is done. We could just return this info and we could fix the graph by adding buffers that slow down the edges by this amount in order to line up the graphs. Furthermore, in order to calculate the cycles until valid data, we only need to use the global latency values previously calculated (plus any extra port delay).
   However, in order to reduce the amount of units added to the graph, we can improve the calculated results by shifting the edge delays around. Any edge delay can be shifted down or up a node by ajusting the edge delays and the global latencies accordingly of the node inputs and outputs. We can move edge delays up, which involves increasing the inputs delays or we can move edge delays down which involves increasing the outputs delays. 

   TODO:
   We try to move edge delays up as much as possible since source units can delay the production of data, thus avoiding having to insert a buffer when we can just have the source delay the production of data.

   However a better algorithm might require representing all these constrains in some form of linear integer programming problem and having to solve constrains 

   */

  COM_Unit* units = graph.units.head;
  COM_Edge* edges = graph.edges.head;

  struct DELAY_Data{
    // Global latency
    Array<int> globalInputLatency;
    Array<int> globalOutputLatency;

    // Extra delay added to port to align data
    Array<int> inputExtraDelay;
    Array<int> outputExtraDelay;
    bool delaySet;
  };

  struct DELAY_EdgeData{
    bool isAny;
  };

  int count = 0;
  int inputCount = 0;
  int outputCount = 0;
  for(COM_UnitNode* ptr = order.head; ptr; ptr = ptr->next){
    COM_Unit* unit = ptr->v;
    DELAY_Data* data = PushStruct<DELAY_Data>(temp);
    Assert(!unit->general);
    unit->general = data;

    if(unit->decl == BasicDeclaration::input){
      inputCount += 1;
    }
    if(unit->decl == BasicDeclaration::output){
      outputCount = unit->numberInputs;
    }
  }

  // Initialize =================================================================
  for(COM_UnitNode* ptr = order.head; ptr; ptr = ptr->next){
    COM_Unit* unit = ptr->v;
    FUDeclaration* decl = unit->decl;
    DELAY_Data* data = (DELAY_Data*) unit->general;

    data->globalInputLatency = PushArray<int>(temp,unit->numberInputs);
    data->globalOutputLatency = PushArray<int>(temp,decl->outputs.size);
    data->inputExtraDelay = PushArray<int>(temp,unit->numberInputs);
    data->outputExtraDelay = PushArray<int>(temp,decl->outputs.size);
  }

  FUDeclaration* varBuffer = DECL_GetVariableBufferType();
  for(COM_Edge* edge = edges; edge; edge = edge->next){
    DELAY_EdgeData* data = PushStruct<DELAY_EdgeData>(temp);
    Assert(!edge->general);
    edge->general = data;
    
    if(edge->out->decl == varBuffer){
      data->isAny = true;
    }
  }

  // Iteration ==================================================================
  for(COM_UnitNode* ptr = order.head; ptr; ptr = ptr->next){
    COM_Unit* unit = ptr->v;
    FUDeclaration* decl = unit->decl;
    DELAY_Data* data = (DELAY_Data*) unit->general;

    // Calculate output global latency from input latency =========================
    for(int outPort = 0; outPort < data->globalOutputLatency.size; outPort++){
      DECL_PortInfo outInfo = decl->outputs[outPort];

      // TODO: Take another look at isAny and properly propagate it if possible.

      Array<int> dependPorts = {};
      dependPorts = PushArrayRange(0,data->globalInputLatency.size,temp);

      // Optimization, for now we care more about correctness
#if 0
      if(outInfo.inputDependencies.size > 0){
        dependPorts = outInfo.inputDependencies;
      } else {
        dependPorts = PushArrayRange(0,data->globalInputLatency.size,temp);
      }
#endif
      
      int max = INT_MIN;
      for(int index : dependPorts){
        max = MAX(max,data->globalInputLatency[index]);
      }

      if(max == INT_MIN){
        max = 0;
      }

      // Add extra latency on inputs to align =======================================
      for(int index : dependPorts){
        if(data->globalInputLatency[index] != max){
          data->inputExtraDelay[index] = max - data->globalInputLatency[index];
        }
      }

      // Output latency is the maximum of input latency of dependent nodes plus the units own output delay
      data->globalOutputLatency[outPort] = max + decl->outputs[outPort].delay;
      
#if 0
      // Align inputs so that they arrive at the unit at the same time ==============
      for(int index : dependPorts){
        data->globalInputLatency[index] = max;
      }
#endif
    }

    // Propagate global latency ===================================================
    for(COM_Edge* edge = edges; edge; edge = edge->next){
      if(edge->out == unit){
        COM_Unit* other = edge->in;
        DELAY_Data* otherData = (DELAY_Data*) other->general;

        otherData->globalInputLatency[edge->inPort] = data->globalOutputLatency[edge->outPort] + edge->delay;
      }
    }
  }
  
  // Delays is the amount of cycles that we must delay a given port in order for things to line up.
  // 

  // TODO: Handle any delay edges in order to support 
  {
    auto Repr = [](COM_Unit* unit,COM_Edge* edge,Arena* out) -> DOT_Info{
      DOT_Info res = {};
      if(unit){
        DELAY_Data* data = (DELAY_Data*) unit->general;

        int nodeDelay = INT_MAX;
        for(int delay : data->globalInputLatency){
          nodeDelay = MIN(nodeDelay,delay);
        }
        if(nodeDelay == INT_MAX){
          nodeDelay = 0;
        }
        res.content = PushString(out,"%.*s (%d)",UN(unit->name),nodeDelay);
      }
      if(edge){
        DELAY_Data* outData = (DELAY_Data*) edge->out->general;
        DELAY_Data* inData = (DELAY_Data*) edge->in->general;

        int extraOut = outData->outputExtraDelay[edge->outPort];
        int extraIn = inData->inputExtraDelay[edge->inPort];

        res.outContent = PushString(out,"(%d - %d)",outData->globalOutputLatency[edge->outPort],extraOut);
        res.content = PushString(out,"%d -> %d",edge->outPort,edge->inPort);
        res.inContent = PushString(out,"(%d - %d)",inData->globalInputLatency[edge->inPort],extraIn);
      }

      return res;
    };

    String label = "Global latency, Node: Contains the minimum latency of every input edge. Edges near nodes: (Global latency - extra delay), Edges middle: port connection";
    COM_DebugOutputDotGraph("GlobalLatency.dot",label,units,edges,Repr);
  }

  // Output edge delay ==========================================================
  {
    auto Repr = [](COM_Unit* unit,COM_Edge* edge,Arena* out) -> DOT_Info{
      DOT_Info res = {};
      if(unit){
        DELAY_Data* data = (DELAY_Data*) unit->general;

        int nodeDelay = INT_MAX;
        for(int delay : data->globalInputLatency){
          nodeDelay = MIN(nodeDelay,delay);
        }
        if(nodeDelay == INT_MAX){
          nodeDelay = 0;
        }
        res.content = PushString(out,"%.*s (%d)",UN(unit->name),nodeDelay);
      }
      if(edge){
        DELAY_Data* outData = (DELAY_Data*) edge->out->general;
        DELAY_Data* inData = (DELAY_Data*) edge->in->general;

        int extraOut = outData->outputExtraDelay[edge->outPort];
        int extraIn = inData->inputExtraDelay[edge->inPort];

        res.content = PushString(out,"%d",extraOut + extraIn);
      }

      return res;
    };

    String label = "Global latency, Node: Contains the minimum latency of every input edge. Edges near nodes: (Global latency - extra delay), Edges middle: port connection";
    COM_DebugOutputDotGraph("EdgeDelay.dot",label,units,edges,Repr);
  }
  
  // Pack result ================================================================
  Array<int> inputDelays = PushArray<int>(outArena,inputCount);
  Array<int> outputLatencies = {};
  
  for(COM_Unit* ptr = units; ptr; ptr = ptr->next){
    FUDeclaration* decl = ptr->decl;
    DELAY_Data* data = (DELAY_Data*) ptr->general;
    
    if(decl == BasicDeclaration::input){
      inputDelays[ptr->special] = data->outputExtraDelay[0];
    }
    if(decl == BasicDeclaration::output){
      outputLatencies = CopyArray(data->globalInputLatency,outArena);
    }
  }

  // TODO: We are currently processing things based on latencies. We can just convert latencies into delays
  //       and interact with the graph that way. A delay can be pushed across units (we can remove the delay of 
  //       an edge by changing the delays of the units and the edges that the delay affects).
  //       In theory this should make things simpler, the final algorithm purpose is to push delays towards
  //       input and output units, trying to minimize the amount of extra buffers needed to insert.
  //       We could even try to check if we could transform the problem into a optimization problem that 
  //       we can then solve by minimization. Do not know if this is actually needed to obtain the minimum values
  //       but could try.

  COM_PortCycles* portHead = 0;
  COM_PortCycles* portTail = 0;

  COM_EdgeDelay* head = 0;
  COM_EdgeDelay* tail = 0;
  for(COM_Edge* edge = edges; edge; edge = edge->next){
    DELAY_EdgeData* edgeData = (DELAY_EdgeData*) edge->general;
    DELAY_Data* outData = (DELAY_Data*) edge->out->general;
    DELAY_Data* inData = (DELAY_Data*) edge->in->general;

    int outputDelay = outData->outputExtraDelay[edge->outPort];
    int inputDelay = inData->inputExtraDelay[edge->inPort];

    int edgeTotalDelay = inputDelay + outputDelay;
    Assert(edgeTotalDelay >= 0);

    bool isComputation = DECL_IsComputeWithDelay(edge->in->decl);
    bool canPushToOut  = DECL_IsSource(edge->out->decl);
    bool canPushToIn   = DECL_IsSink(edge->in->decl);
    
    if(edge->out->decl == DECL_GetVariableBufferType()){
      canPushToOut = 1;
   }

    // Already pushed delay for input and outputs =================================
    if(edge->out->decl == BasicDeclaration::input ||
       edge->in->decl  == BasicDeclaration::output){
      edgeTotalDelay = 0;

      canPushToOut = false;
      canPushToIn = false;
    }

    if(isComputation || canPushToIn){
      canPushToIn = false;

      COM_PortCycles* d = PushStruct<COM_PortCycles>(outArena);
      d->unit = edge->in;
      d->port = edge->inPort;
      d->dir = Direction_INPUT;
      d->extraDelay = inData->globalInputLatency[edge->inPort];
      outData->delaySet = true;

      LL_Append(portHead,portTail,next,d);

      edgeTotalDelay = 0;
    }

    if(canPushToOut){
      canPushToIn = false;

      COM_PortCycles* d = PushStruct<COM_PortCycles>(outArena);
      d->unit = edge->out;
      d->port = edge->outPort;
      d->dir = Direction_OUTPUT;
      d->extraDelay = edgeTotalDelay;
      outData->delaySet = true;

      LL_Append(portHead,portTail,next,d);

      edgeTotalDelay = 0;
    }

    // TODO: nocheckin: Need to store the amount of delays for variable buffers somewhere.
    if(edgeTotalDelay != 0 && !edgeData->isAny){
      COM_EdgeDelay* node = PushStruct<COM_EdgeDelay>(outArena);
      node->delay = edgeTotalDelay;
      node->edge = edge;
      
      LL_Append(head,tail,next,node);
    }
  }

  {
    auto Repr = [&](COM_Unit* unit,COM_Edge* edge,Arena* out) -> DOT_Info{
      DOT_Info res = {};
      if(unit){
        DELAY_Data* data = (DELAY_Data*) unit->general;

        int nodeDelay = INT_MAX;
        for(int delay : data->globalInputLatency){
          nodeDelay = MIN(nodeDelay,delay);
        }
        if(nodeDelay == INT_MAX){
          nodeDelay = 0;
        }
        res.content = PushString(out,"%.*s (%d)",UN(unit->name),nodeDelay);
      }
      if(edge){
        for(COM_PortCycles* delay = portHead; delay; delay = delay->next){
          if(edge->out == delay->unit){
            res.outContent = PushString(out,"%d",delay->extraDelay);
          }
          if(edge->in == delay->unit){
            res.inContent = PushString(out,"%d",delay->extraDelay);
          }
        }

        res.content = PushString(out,"%d -> %d",edge->outPort,edge->inPort);
      }

      return res;
    };

    String label = "Port delays";
    COM_DebugOutputDotGraph("PortDelay.dot",label,units,edges,Repr);
  }
   
  COM_ClearGeneralPtr(units);
  COM_ClearGeneralPtr(edges);

  COM_DelayResult res = {};
  res.edgeDelays = head;
  res.portCyclesUntilValidData = portHead;
  res.inputDelays = inputDelays;
  res.outputLatencies = outputLatencies;

  return res;
}

COM_Graph COM_Flatten(COM_Graph in,Arena* out){
  TEMP_REGION(temp,out);

  COM_CopyResult copied = COM_Copy(in,false,out);
  COM_Graph graph = copied.result;

  void* MARK_TO_DELETE = (void*) 0x1;

  struct Work{
    Work* next;
    COM_Unit* toProcess;
  };

  Work* workHead = 0;
  Work* workTail = 0;

  for(COM_Unit* ptr = graph.units.head; ptr; ptr = ptr->next){
    if(DECL_IsComposite(ptr->decl)){
      Work* w = PushStruct<Work>(temp);
      w->toProcess = ptr;
      LL_Append(workHead,workTail,next,w);
    }
  }

  while(workHead){
    Work* w = workHead;
    LL_PopFront(workHead,workTail,next);

    COM_Unit* unit = w->toProcess;

    // Maps from default graph to unit in new flattened graph.
    TrieMap<COM_Unit*,COM_Unit*>* unitMap = PushTrieMap<COM_Unit*,COM_Unit*>(temp);
    
    COM_Graph subGraph = unit->decl->baseGraph;
    COM_Unit* outputUnit = COM_GetOutputUnit(subGraph);
      
    for(COM_Unit* u = subGraph.units.head; u; u = u->next){
      // Never add input or output units
      if(DECL_IsInput(u->decl) || DECL_IsOutput(u->decl)){
        continue;
      }

      String newName = PushString(out,"%.*s_%.*s",UN(unit->name),UN(u->name));

      COM_Unit* newUnit = COM_PushUnit(&graph,newName,u->decl,out);
      unitMap->Insert(u,newUnit);

      if(DECL_IsComposite(newUnit->decl)){
        Work* w = PushStruct<Work>(temp);
        w->toProcess = newUnit;
        LL_Append(workHead,workTail,next,w);
      }
    }

    // Handle edges that have unit as input =======================================
    for(COM_Edge* outerEdge = graph.edges.head; outerEdge; outerEdge = outerEdge->next){
      if(outerEdge->in != unit){
        continue;
      }

      int inputIndex = outerEdge->inPort;

      for(COM_Edge* innerEdge = subGraph.edges.head; innerEdge; innerEdge = innerEdge->next){
        if(DECL_IsInput(innerEdge->out->decl) && innerEdge->out->special == inputIndex){
          outerEdge->general = MARK_TO_DELETE;

          COM_Edge* newEdge = COM_PushEdge(&graph,out);
          newEdge->out = outerEdge->out;
          newEdge->outPort = outerEdge->outPort;
          newEdge->in = unitMap->GetOrFail(innerEdge->in);
          newEdge->inPort = innerEdge->inPort;
          newEdge->delay = outerEdge->delay + innerEdge->delay;
        }
      }
    }

    // Handle edges that have unit as output ======================================
    for(COM_Edge* innerEdge = subGraph.edges.head; innerEdge; innerEdge = innerEdge->next){
      if(!DECL_IsOutput(innerEdge->in->decl)){
        continue;
      } 

      for(COM_Edge* outerEdge = graph.edges.head; outerEdge; outerEdge = outerEdge->next){
        if(outerEdge->out == unit){
          outerEdge->general = MARK_TO_DELETE;

          COM_Edge* newEdge = COM_PushEdge(&graph,out);
          newEdge->out = unitMap->GetOrFail(innerEdge->out);
          newEdge->outPort = innerEdge->outPort;
          newEdge->in = outerEdge->in;
          newEdge->inPort = outerEdge->inPort;
          newEdge->delay = outerEdge->delay + innerEdge->delay;
        }
      }
    }

    // Handle inner edges only ====================================================
    for(COM_Edge* innerEdge = subGraph.edges.head; innerEdge; innerEdge = innerEdge->next){
      if(DECL_IsInput(innerEdge->out->decl) || DECL_IsOutput(innerEdge->in->decl)){
        continue;
      }

      COM_Edge* newEdge = COM_PushEdge(&graph,out);
      newEdge->out = unitMap->GetOrFail(innerEdge->out);
      newEdge->outPort = innerEdge->outPort;
      newEdge->in = unitMap->GetOrFail(innerEdge->in);
      newEdge->inPort = innerEdge->inPort;
      newEdge->delay = innerEdge->delay;
    }

    // Remove edges marked to remove ==============================================
    if(1){
      COM_Edge* next = 0;
      COM_Edge* prev = 0;
      for(COM_Edge* ptr = graph.edges.head; ptr; ptr = next){
        next = ptr->next;

        if(ptr->general == MARK_TO_DELETE){
          ptr->general = 0;
          LL_Remove(graph.edges.head,graph.edges.tail,next,prev,ptr);
          ptr->next = 0;
          LL_PushNoTail(graph.freeEdges,next,ptr);
        } else {
          prev = ptr;
        }
      }
    }

    // Remove the unit ============================================================
    if(1){
      COM_Unit* next = 0;
      COM_Unit* prev = 0;
      for(COM_Unit* ptr = graph.units.head; ptr; ptr = next){
        next = ptr->next;

        if(ptr == unit){
          LL_Remove(graph.units.head,graph.units.tail,next,prev,ptr);
          ptr->next = 0;
          LL_PushNoTail(graph.freeUnits,next,ptr);
        } else {
          prev = ptr;
        }
      }
    }
  }

  return graph;

  // Unit 0 port A has edge to Unit X port B.
  // Unit X is composite and has edge from Input B to unit Y port D.
  // Flattened we get, unit 0 port A has edge to unit Y port D
  // Which means that we need to get the input edge.
  // Because we can have multiple edges from input to node, need to iterate inside edges as well.
  // Output is the same except the edges we iterate once are inside and the edges that can repeat are outside.

#if 0
  Pair<Accelerator*,AcceleratorMapping*> pair = CopyAcceleratorWithMapping(accel,AcceleratorPurpose_FLATTEN,true,temp);
  Accelerator* newAccel = pair.first;
  
  Pool<FUInstance*> compositeInstances = {};
  Pool<FUInstance*> toRemove = {};

  TrieMap<StaticId,int>* staticToIndex = PushTrieMap<StaticId,int>(temp);
  SubMap* subMappingDone = PushTrieMap<SubMappingInfo,PortInstance>(globalPermanent);
  
  for(int i = 0; i < times; i++){
    for(FUInstance* instPtr : newAccel->allocated){
      FUInstance* inst = instPtr;

      bool containsStatic = false;
      containsStatic = inst->isStatic || inst->declaration->staticUnits != nullptr;
      // TODO: For now we do not flatten units that are static or contain statics. It messes merge configurations and still do not know how to procceed. Need to beef merge up a bit before handling more complex cases. The problem was that after flattening statics would become shared (unions) and as such would appear in places where they where not supposed to appear.

      // TODO: Maybe static and shared units configurations could be stored in a separated structure.
      if(inst->declaration->baseCircuit && !containsStatic){
        FUInstance** ptr = compositeInstances.Alloc();

        *ptr = instPtr;
      }
    }

    if(compositeInstances.Size() == 0){
      break;
    }

    TrieMap<int,int>* sharedToFirstChildIndex = PushTrieMap<int,int>(temp);

    int freeSharedIndex = GetFreeShareIndex(newAccel); //(maxSharedIndex != -1 ? maxSharedIndex + 1 : 0);
    int count = 0;
    for(FUInstance** instPtr : compositeInstances){
      FUInstance* inst = (*instPtr);

      Assert(inst->declaration->baseCircuit);

      count += 1;
      Accelerator* circuit = inst->declaration->baseCircuit;
      FUInstance* outputInstance = GetOutputInstance(&circuit->allocated);

      int savedSharedIndex = freeSharedIndex;
      int instSharedIndex = freeSharedIndex;
      if(inst->sharedEnable){
        // Flattening a shared unit
        int* val = sharedToFirstChildIndex->Get(inst->sharedIndex);

        if(val){
          sharedToFirstChildIndex->Insert(inst->sharedIndex,freeSharedIndex);
        } else {
          freeSharedIndex = *val;
        }
      }

      TrieMap<int,int>* sharedToShared = PushTrieMap<int,int>(temp);
      //std::unordered_map<int,int> sharedToShared;
      // Create new instance and map then
      AcceleratorMapping* map = MappingSimple(circuit,newAccel,temp); // TODO: Leaking

      for(FUInstance* ptr : circuit->allocated){
        FUInstance* circuitInst = ptr;
        if(circuitInst->declaration->type == FUDeclarationType_SPECIAL){
          continue;
        }

        String newName = PushString(globalPermanent,"%.*s_%.*s",UN(inst->name),UN(circuitInst->name));

        // We are copying the instance but some differences are gonna happen in relation to static and config sharing. 
        FUInstance* newInst = CopyInstance(newAccel,circuitInst,true,newName);
        MappingInsertEqualNode(map,circuitInst,newInst);

        if(circuitInst->isStatic){
          bool found = false;
          int shareIndex = 0;
          for(auto iter : staticToIndex){
            if(iter.first.parent == inst->declaration && CompareString(iter.first.name,circuitInst->name)){
              found = true;
              shareIndex = iter.second;
              break;
            }
          }

          if(!found){
            shareIndex = GetFreeShareIndex(newAccel);

            StaticId id = {};
            id.name = circuitInst->name;
            id.parent = inst->declaration;
            staticToIndex->Insert(id,shareIndex);
          }

          ShareInstanceConfig(newInst,shareIndex);
        } else if(circuitInst->sharedEnable && inst->sharedEnable){
          int* val = sharedToShared->Get(circuitInst->sharedIndex);

          if(val){
            ShareInstanceConfig(newInst,*val);
          } else {
            int newIndex = GetFreeShareIndex(newAccel);

            sharedToShared->Insert(circuitInst->sharedIndex,newIndex);

            ShareInstanceConfig(newInst,newIndex);
          }
        } else if(inst->sharedEnable){ // Currently flattening instance is shared
          ShareInstanceConfig(newInst,instSharedIndex); // Always use the same inst index
        } else if(circuitInst->sharedEnable){
          int* val = sharedToShared->Get(circuitInst->sharedIndex);

          if(val){
            ShareInstanceConfig(newInst,*val);
          } else {
            int newIndex = freeSharedIndex;
            
            sharedToShared->Insert(circuitInst->sharedIndex,newIndex);

            ShareInstanceConfig(newInst,newIndex);
            freeSharedIndex = GetFreeShareIndex(newAccel);
          }
        }
      }

      if(inst->sharedEnable && savedSharedIndex > freeSharedIndex){
        freeSharedIndex = savedSharedIndex;
      }

      // TODO: All these iterations could be converted to a single loop where inside we check if its input,output or inernal edge
      // Add accel edges to output instances
      for(EdgeIterator iter = IterateEdges(newAccel); iter.IsValid(); iter.Next()){
        Edge edge = iter.Value();

        if(edge.units[0].inst == inst){
          for(EdgeIterator iter2 = IterateEdges(circuit); iter2.IsValid(); iter2.Next()){
            Edge circuitEdge = iter2.Value();

            if(circuitEdge.units[1].inst == outputInstance && circuitEdge.units[1].port == edge.units[0].port){
              FUInstance* other = MappingMapOutput(map,circuitEdge.units[0]).inst;

              if(other == nullptr){
                continue;
              }

              FUInstance* out = other;
              FUInstance* in = edge.units[1].inst;
              int outPort = circuitEdge.units[0].port;
              int inPort = edge.units[1].port;
              int delay = edge.delay + circuitEdge.delay;

              SubMappingInfo t = {};

              t.subDeclaration = inst->declaration;
              t.higherName = inst->name;
              t.isInput = false;
              t.subPort = circuitEdge.units[1].port;

              subMappingDone->Insert(t,{in,inPort});
              
              ConnectUnits(out,outPort,in,inPort,delay);
            }
          }
        }
      }

      // Add accel edges to input instances
      for(EdgeIterator iter = IterateEdges(newAccel); iter.IsValid(); iter.Next()){
        Edge edge = iter.Value();

        //Edge* edge = &edgeInst;
        if(edge.units[1].inst == inst){
          FUInstance* circuitInst = GetInputInstance(&circuit->allocated,edge.units[1].port);

          for(EdgeIterator iter2 = IterateEdges(circuit); iter2.IsValid(); iter2.Next()){
            Edge circuitEdge = iter2.Value();

            if(circuitEdge.units[0].inst == circuitInst){
              FUInstance* other = MappingMapInput(map,circuitEdge.units[1]).inst;

              if(other == nullptr){
                continue;
              }

              FUInstance* out = edge.units[0].inst;
              FUInstance* in = other;
              int outPort = edge.units[0].port;
              int inPort = circuitEdge.units[1].port;
              int delay = edge.delay + circuitEdge.delay;

              SubMappingInfo t = {};

              t.subDeclaration = inst->declaration;
              t.higherName = inst->name;
              t.isInput = true;
              t.subPort = edge.units[1].port;
              
              subMappingDone->Insert(t,{out,outPort});
              
              ConnectUnits(out,outPort,in,inPort,delay);
            }
          }
        }
      }

      // Add circuit specific edges
      for(EdgeIterator iter = IterateEdges(circuit); iter.IsValid(); iter.Next()){
        Edge edge = iter.Value();

        FUInstance* otherInput = MappingMapOutput(map,edge.units[0]).inst;
        FUInstance* otherOutput = MappingMapInput(map,edge.units[1]).inst;

        if(otherInput == nullptr || otherOutput == nullptr){
          continue;
        }

        FUInstance* out = otherInput;
        FUInstance* in = otherOutput;
        int outPort = edge.units[0].port;
        int inPort = edge.units[1].port;
        int delay = edge.delay;

        ConnectUnits(out,outPort,in,inPort,delay);
      }

      // Add input to output specific edges
      for(EdgeIterator iter = IterateEdges(newAccel); iter.IsValid(); iter.Next()){
        Edge edge1 = iter.Value();

        if(edge1.units[1].inst == inst){
          PortInstance input = edge1.units[0];
          FUInstance* circuitInput = GetInputInstance(&circuit->allocated,edge1.units[1].port);

          for(EdgeIterator iter2 = IterateEdges(newAccel); iter2.IsValid(); iter2.Next()){
            Edge edge2 = iter2.Value();

            if(edge2.units[0].inst == inst){
              PortInstance output = edge2.units[1];
              int outputPort = edge2.units[0].port;

              for(EdgeIterator iter3 = IterateEdges(newAccel); iter3.IsValid(); iter3.Next()){
                Edge circuitEdge = iter3.Value();

                if(circuitEdge.units[0].inst == circuitInput
                   && circuitEdge.units[1].inst == outputInstance
                   && circuitEdge.units[1].port == outputPort){
                  int delay = edge1.delay + circuitEdge.delay + edge2.delay;

                  ConnectUnits(input,output,delay);
                }
              }
            }
          }
        }
      }

      RemoveFUInstance(newAccel,*instPtr);
    }

    toRemove.Clear();
    compositeInstances.Clear();
  }

  toRemove.Clear(true);
  compositeInstances.Clear(true);

  newAccel->name = accel->name;
  
  return {newAccel,subMappingDone};
#endif
}
