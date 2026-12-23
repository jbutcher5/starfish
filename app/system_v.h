#pragma once
#include <stdint.h>
#include "ir_gen.h"
#include "util.h"

typedef struct {
  List offets;
} SysVAlloc;

typedef struct {
  HashMap offsets;
  uint16_t current_offsets;
  List sysv_code;
  HashMap fn_signatures;
  uint64_t if_index;
  List scope;
} Environment;

typedef struct {
  uint16_t offset;
  uint16_t size;
} SizedOffset;

typedef enum {
    AX,
    BX,
    CX,
    DX,
    DI,
    SI,
    R8,
    R9,
    BP
} RegPrefix;

typedef struct {
  RegPrefix tag;

  uint16_t size;
  uint16_t offset;
} Register;

typedef struct {
  enum {
    SysVLoadMemory,
    SysVStringLiteral,
    SysVImmediate,
    SysVLoadRef,
    SysVGetVarRef,
    SysVLoadVarRef,
    SysVLoadVar,
    SysVVar,
    SysVEnter,
    SysVCall,
    SysVLeave,
    SysVIfBody1,
    SysVIfBody2,
    SysVIfBody3,
    SysVAsmInline,
    SysVMov
  } tag;

  union {
    SizedOffset SysVLoadMemory;

    struct SysVStringLiteral {
      String string; // Non-zero terminated
      uint16_t size;
    } SysVStringLiteral;

    uint64_t SysVImmediate;

    struct SysVLoadRef {
      String identifier;
    } SysVLoadRef;

    struct SysVGetVarRef {
      String identifier;
    } SysVGetVarRef;

    SizedOffset SysVLoadVarRef;

    struct SysVLoadVar {
      String identifier;
    } SysVLoadVar;

    struct SysVVar {
      String identifier;
      uint16_t offset;
      uint16_t size;
    } SysVVar;

    struct SysVEnter {
      String label;
      uint16_t reserved_bytes;
    } SysVEnter;

    uint64_t SysVIfBody1;
    uint64_t SysVIfBody2;
    uint64_t SysVIfBody3;

    struct SysVAsmInline {
      char *as;
    } SysVAsmInline;

    struct SysVMov {
      Register to;
      Register from;
    } SysVMov;

    String SysVCall;
  };
} SysV;

void show_reg(Register reg);
void append_sysv(Environment *env, IR ir);
void _ir_to_sysv_env(List *ir, Environment *env);
List ir_to_sysv(List *ir);
void output_sysv(List sysv);