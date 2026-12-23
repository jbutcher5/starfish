#include "system_v.h"
#include "ir_gen.h"
#include "util.h"
#include <bits/types/cookie_io_functions_t.h>
#include <stdint.h>

const RegPrefix param_order[] = {DI, SI, DX, CX, R8, R9};

extern IRAlloc ir_alloc;
extern SysVAlloc sysv_alloc;

uint32_t djb2_hash(String str) {
  uint32_t hash = 5381;

  for (uint16_t i = 0; i < str.len; i++)
    hash = 33 * hash + str.start[i];

  return hash;
}

void add_variable(Environment *env, String identifier, uint32_t size) {
  // Update the environment's current offset by the variable size.
  env->current_offsets += size;

  // Create a structure representing the variable's memory location.
  SizedOffset memory = {.offset = env->current_offsets, .size = size};

  // Allocate the memory offset information in the system variable space.
  uint32_t handle = list_push(&sysv_alloc.offets, &memory);
  // Retrieve the newly added offset information pointer.
  SizedOffset *var_offset = list_get(&sysv_alloc.offets, handle);

  // Calculate the hash for the given identifier.
  uint32_t hash = djb2_hash(identifier);

  // Map the hash to the variable's memory offset in the environment's map.
  HM_Add(&env->offsets, hash, (void*)var_offset);

  // Push the calculated hash onto the environment's scope stack.
  list_push(&env->scope, (void*)&hash);
}

void pop_variable(Environment *env) {
  uint32_t hash = *(uint32_t*)list_pop(&env->scope);
  SizedOffset memory;

  if (HM_Contains(&env->offsets, hash)) {
    memory = *(SizedOffset*)HM_Get(&env->offsets, hash);
    HM_Remove(&env->offsets, hash);
  
    env->current_offsets -= memory.size;

    // Could free the sysv_alloc.offsets here but don't know the handle
    // and Arena Allocators don't like freeing unless a free list is implemented.
    // because the memory will just be freed at the end of the program it is probably fine
    // not to worry about it.
  }
}

void show_reg(Register reg) {
  if (reg.tag == AX) {
    if (reg.size == 8) {
      printf("rax"); 
    }

    else if (reg.size == 4) {
      printf("eax"); 
    }

    else if (reg.size == 2) {
      printf("ax"); 
    }

    else if (reg.size == 1) {
      printf("al");
    }
  }

  else if (reg.tag == BX) {
    if (reg.size == 8) {
      printf("rbx"); 
    }

    else if (reg.size == 4) {
      printf( "ebx"); 
    }

    else if (reg.size == 2) {
      printf("bx"); 
    }

    else if (reg.size == 1) {
      printf("bl");
    }
  }

  else if (reg.tag == CX) {
    if (reg.size == 8) {
      printf("rcx"); 
    }

    else if (reg.size == 4) {
      printf("ecx"); 
    }

    else if (reg.size == 2) {
      printf("cx"); 
    }

    else if (reg.size == 1) {
      printf("cl");
    }
  }

  else if (reg.tag == DX) {
    if (reg.size == 8) {
      printf("rdx"); 
    }

    else if (reg.size == 4) {
      printf("edx"); 
    }

    else if (reg.size == 2) {
      printf("dx"); 
    }

    else if (reg.size == 1) {
      printf("dl");
    }
  }

  if (reg.tag == BP) {
    printf("[rbp-%d]", reg.offset);
  }
}

void mov(Register to, Register from) {
    if (to.size < 4 && !to.offset) {
      Register to64 = to;
      to64.size = 4;
      
      printf("\n\txor "), show_reg(to64),
      printf(", "), show_reg(to64);
    }
  
    printf("\n\tmov "), show_reg(to),
    printf(", "), show_reg(from);
}

void append_sysv(Environment *env, IR ir) {
  if (ir.tag == IRVar) {
    SysV var;
    var.tag = SysVVar;
    var.SysVVar.identifier = ir.IRVar.identifier;

    Type *t = list_get(&ir_alloc.types, ir.IRVar.type);
    IR *node = list_get(&ir_alloc.ir_nodes, ir.IRVar.node);

    uint32_t size = type_size(*t);
    append_sysv(env, *node);

    add_variable(env, ir.IRVar.identifier, size);
    var.SysVVar.offset = env->current_offsets;
    var.SysVVar.size = size;
    
    list_push(&env->sysv_code, (void*)&var);
  }

  else if (ir.tag == IRCCall) {
    uint32_t key = djb2_hash(ir.IRFunc.type.identifier);
    HM_Add(&env->fn_signatures, key, &ir.IRCCall);
  }

  else if (ir.tag == IRFunc) {
    // Idk maybe just insert params as IRVars

    // Does offsets need to be a hashmap of hashmaps? 

    uint32_t key = djb2_hash(ir.IRFunc.type.identifier);
    HM_Add(&env->fn_signatures, key, &ir.IRFunc.type);

    SysV enter;
    enter.tag = SysVEnter;
    enter.SysVEnter.label = ir.IRFunc.type.identifier;

    list_push(&env->sysv_code, (void *)&enter);
    void *enter_sysv = list_get(&env->sysv_code, env->sysv_code.size - 1);

    List *body = list_get(&ir_alloc.lists, ir.IRFunc.body);

    uint32_t scope_size = env->scope.size;
  
    for (uint32_t i = 0; i < body->size; i++) {
      append_sysv(env, *(IR *)list_get(body, i));
    }

    uint32_t difference = env->scope.size - scope_size;

    ((SysV*)enter_sysv)->SysVEnter.reserved_bytes = env->current_offsets;

    // Cull the scope

    for (; difference; difference--) {
      pop_variable(env);
    }

    SysV leave = {.tag = SysVLeave};
    list_push(&env->sysv_code, (void *)&leave);
  }

  else if (ir.tag == IRCall) {
    List *parameters = list_get(&ir_alloc.lists, ir.IRCall.parameters);
    
    String identifier = ir.IRCall.identifier;
    uint32_t hash = djb2_hash(identifier);

    FuncSignature *signature = HM_Get(&env->fn_signatures, hash);
    List *func_args = list_get(&ir_alloc.lists, signature->param_types);

    if (func_args->size != parameters->size) {
      puts("Function argument-parameter missmatch.");
      exit(2);
    }

    List *parameter_sizes = list_get(&ir_alloc.lists, signature->param_types);
    
    // Register allocation for arguments based on System V ABI
    // System V ABI convention for arguments:
    // RDI, RSI, RDX, RCX, R8, R9 for the first 6 integer/pointer arguments.
    Register sysv_arg_registers[] = {
        {.tag = DI}, {.size = 8},
        {.tag = SI}, {.size = 8},
        {.tag = DX}, {.size = 8},
        {.tag = CX}, {.size = 8},
        {.tag = R8}, {.size = 8},
        {.tag = R9}, {.size = 8}
    };

    // Iterate over parameters and load them into argument registers based on size.
    for (uint32_t i = 0; i < parameters->size; i++) {
        IR *param_ir = list_get(parameters, i);

        Type *arg_type = list_get(parameter_sizes, i);

        uint8_t size = type_size(*arg_type);

        Register register_target = sysv_arg_registers[i];

        Register accumulator = {.tag = AX};

        SysV mov = {.tag = SysVMov, .SysVMov = {.to = register_target, .from = accumulator}};

        list_push(&env->sysv_code, &mov);
    }

    SysV call = {.tag = SysVCall};
    call.SysVCall = identifier;
    list_push(&env->sysv_code, (void *)&call);
  }

  else if (ir.tag == IRIf) {
    SysV if1, if2, if3;

    if1.tag = SysVIfBody1;
    if2.tag = SysVIfBody2;
    if3.tag = SysVIfBody3;

    if1.SysVIfBody1 = env->if_index;
    if2.SysVIfBody2 = env->if_index;
    if3.SysVIfBody3 = env->if_index;

    env->if_index += 2;

    IR *condition = list_get(&ir_alloc.ir_nodes, ir.IRIf.condition);
    IR *a = list_get(&ir_alloc.ir_nodes, ir.IRIf.a);
    IR *b = list_get(&ir_alloc.ir_nodes, ir.IRIf.b);

    append_sysv(env, *condition);
    list_push(&env->sysv_code, (void*)&if1);
    append_sysv(env, *a);
    list_push(&env->sysv_code, (void*)&if2);
    append_sysv(env, *b);
    list_push(&env->sysv_code, (void*)&if3);
  }

  else if (ir.tag == IRVarRef) {
    uint32_t hash = djb2_hash(ir.IRVarRef);

    if (!HM_Contains(&env->offsets, hash)) {
      exit(3);
    }

    SizedOffset *memory = HM_Get(&env->offsets, hash);
    
    SysV varref = {.tag = SysVLoadVarRef, .SysVLoadVarRef = *memory};

    list_push(&env->sysv_code, (void*)&varref);
  }

  else if (ir.tag == IRInt) {
    SysV immediate = {.tag = SysVImmediate, .SysVImmediate = ir.IRInt};
    list_push(&env->sysv_code, (void *)&immediate);
  }
}

List ir_to_sysv(List *ir) {
  Environment env = {
    HM_Create(64),
    0,
    list_new(sizeof(SysV)),
    HM_Create(64),
    0,
    list_new(sizeof(uint32_t))
  };

  for (uint32_t i = 0; i < ir->size; i++) {
    append_sysv(&env, *(IR *)list_get(ir, i));
  }

  HM_Free(&env.offsets);
  HM_Free(&env.fn_signatures);
  list_free(&env.scope);

  return env.sysv_code;
}

void output_sysv(List sysv) {
  puts("global main\nsection .note.GNU-stack\nsection .text");

  for (int i = 0; i < sysv.size; i++) {
    SysV *instruction = list_get(&sysv, i);

    if (instruction->tag == SysVVar) {
      uint16_t offset = instruction->SysVVar.offset;
      uint16_t size = instruction->SysVVar.size;

      Register to = (Register){.tag = BP, .offset = offset};
      Register from = (Register){.tag = AX, .size = size};
      
      mov(to, from);
    }

    else if (instruction->tag == SysVLoadVarRef) {
      uint16_t offset = instruction->SysVLoadVarRef.offset;
      uint16_t size = instruction->SysVLoadVarRef.size;

      Register to = (Register){.tag = AX, .size = size};
      Register from = (Register){.tag = BP, .offset = offset};

      mov(to, from);
    }

    else if (instruction->tag == SysVImmediate) {
      printf("\n\tmov rax, %d", instruction->SysVImmediate);
    }

    else if (instruction->tag == SysVEnter) {
      char buffer[128];
      to_str(instruction->SysVEnter.label, buffer, 128);
      
      printf("\n%s:\n\tpush rbp\n\tmov rbp, rsp\n\tsub rsp, %d", buffer, instruction->SysVEnter.reserved_bytes);
    }

    else if (instruction->tag == SysVLeave) {
      printf("\n\tmov rsp, rbp\n\tpop rbp\n\tret");
    }

    else if (instruction->tag == SysVCall) {
      char buffer[128];
      to_str(instruction->SysVCall, buffer, 128);
      printf("\n\tcall %s", buffer);
    }

    else if (instruction->tag == SysVIfBody1) {
      printf("\n\tcmp rax, 0");
      printf("\n\tje I%d", instruction->SysVIfBody1);
    }

    else if (instruction->tag == SysVIfBody2) {
      printf("\n\tjmp I%d", instruction->SysVIfBody2 + 1);
      printf("\nI%d:", instruction->SysVIfBody2);
    }

    else if (instruction->tag == SysVIfBody3) {
      printf("\nI%d:", instruction->SysVIfBody3 + 1);
    }
  }
}

