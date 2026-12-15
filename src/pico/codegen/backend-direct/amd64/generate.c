#include "platform/machine_info.h"
#if ARCH == AMD64
#include <inttypes.h>
#include <stdio.h>
#include <string.h>

#include "data/num.h"
#include "data/stringify.h"
#include "platform/signals.h"
#include "platform/machine_info.h"
#include "platform/memory/executable.h"
#include "platform/memory/arena.h"
#include "platform/terminal.h"

#include "data/stream.h"
#include "components/pretty/string_printer.h"
#include "components/pretty/stream_printer.h"

#include "pico/data/error.h"
#include "pico/codegen/backend-direct/generate.h"
#include "pico/codegen/backend-direct/internal.h"
#include "pico/codegen/backend-direct/polymorphic.h"
#include "pico/codegen/backend-direct/foreign_adapters.h"
#include "pico/values/modular.h"
#include "pico/codegen/backend-direct/address_env.h"
#include "pico/eval/call.h"

#define STACK_ALIGN 8

/* Code Generation Assumptions:
 * • All expressions evaluate to integers or functions 
 * • All functions are just an address to call to (or jmp to for tail calls) 
 * • All terms are well-typed
 * 
 * On the calling convention used:
 * Calling a function:
 * • Push all arguments onto the stack in left-right order (i.e. rightmost arg
 *   is top of stack)
 */

// Internal functions
static void generate_entry(size_t out_sz, Target target, Allocator* a, ErrorPoint* point);
static void generate_exit(size_t out_sz, Target target, Allocator* a, ErrorPoint* point);

LinkData bd_generate_toplevel(TopLevel top, Environment* env, CodegenContext ctx) {
    Allocator* a = ctx.a;
    InternalLinkData links = (InternalLinkData) {
        .links = (LinkData) {
            .external_code_links = mk_sym_sarr_amap(8, a),
            .ec_links = mk_link_meta_array(8, a),
            .ed_links = mk_link_meta_array(8, a),
            .code_starts = mk_u64_array(8, a),
            .cc_links = mk_link_meta_array(8, a),
            .cd_links = mk_link_meta_array(8, a),
            .data_starts = mk_u64_array(8, a), .dd_links = mk_link_meta_array(8, a),
            .closure_links = mk_closure_link_array(8, a),
        },
        .gotolinks = mk_sym_sarr_assoc(8, a),
    };

    switch(top.type) {
    case TLDef: {
        // Note: types can only be recursive via 'Name', so we do not recursively bind if
        // generating a type.
        AddressEnv* a_env = mk_address_env(env, a);
        size_t out_sz = pi_size_of(*get_type(top.def.value, ctx.tape));

        ProcDeferArray procs_to_generate = mk_proc_defer_array(4, a);
        InternalContext ictx = {
            .tape = ctx.tape,
            .target = ctx.target,
            .links = &links,
            .procs_to_generate = &procs_to_generate,
            .a = ctx.a,
            .pia = ctx.pia,
            .point = ctx.point,
            .logger = ctx.logger,
        };

        generate_entry(out_sz, ctx.target, a, ctx.point);
        generate_i(top.def.value, a_env, ictx);
        generate_exit(out_sz, ctx.target, a, ctx.point);

        while (procs_to_generate.len != 0) {
            ProcDefer deferred = pop_proc_defer(&procs_to_generate);
            // Note that a function starts at this position
            // Linking is taken care of by generate_deferred_proc.
            push_u64(get_pos(ctx.target.code_aux), &links.links.code_starts);
            generate_deferred_proc(deferred, a_env, ictx);
        }

        delete_address_env(a_env, a);
        break;
    }
    case TLDecl: {
        // Do nothing; open only affects the environment
        break;
    }
    case TLImport: {
        // Do nothing; open only affects the environment
        break;
    }
    case TLExpr: {
        AddressEnv* a_env = mk_address_env(env, a);

        ProcDeferArray procs_to_generate = mk_proc_defer_array(4, a);
        InternalContext ictx = {
            .tape = ctx.tape,
            .target = ctx.target,
            .links = &links,
            .procs_to_generate = &procs_to_generate,
            .a = ctx.a,
            .pia = ctx.pia,
            .point = ctx.point,
            .logger = ctx.logger,
        };

        size_t out_sz = pi_size_of(*get_type(top.expr, ctx.tape));
        generate_entry(out_sz, ctx.target, a, ctx.point);
        generate_i(top.expr, a_env, ictx);
        generate_exit(out_sz, ctx.target, a, ctx.point);

        while (procs_to_generate.len != 0) {
            ProcDefer deferred = pop_proc_defer(&procs_to_generate);
            push_u64(get_pos(ctx.target.code_aux), &links.links.code_starts);
            generate_deferred_proc(deferred, a_env, ictx);
        }

        delete_address_env(a_env, a);
        break;
    }
    }

    // The data chunk may be moved around during code-generation via 'realloc'
    // if it needs to grow. Thus, we backlink data here, to be safe.
    // TODO (INVESTIGATE BUG): check if also backlinking code makes sense?
    for (size_t i = 0; i < links.links.ed_links.len; i++) {
        LinkMetaData link = links.links.ed_links.data[i];
        uint8_t* address_ptr = (get_instructions(ctx.target.target).data + link.source_offset);
        set_unaligned_ptr(address_ptr, ctx.target.data_aux->data + link.dest_offset);
    }
    for (size_t i = 0; i < links.links.cd_links.len; i++) {
        LinkMetaData link = links.links.cd_links.data[i];
        uint8_t* address_ptr = (get_instructions(ctx.target.code_aux).data + link.source_offset);
        set_unaligned_ptr(address_ptr, ctx.target.data_aux->data + link.dest_offset);
    }
    for (size_t i = 0; i < links.links.dd_links.len; i++) {
        LinkMetaData link = links.links.dd_links.data[i];
        uint8_t* address_ptr = (ctx.target.data_aux->data + link.source_offset);
        set_unaligned_ptr(address_ptr, ctx.target.data_aux->data + link.dest_offset);
    }

    return links.links;
}

LinkData bd_generate_expr(SynRef syn, Environment* env, CodegenContext ctx) {
    Allocator* a = ctx.a;
    
    AddressEnv* a_env = mk_address_env(env, a);
    InternalLinkData links = (InternalLinkData) {
        .links = (LinkData) {
            .external_code_links = mk_sym_sarr_amap(8, a),
            .ec_links = mk_link_meta_array(8, a),
            .ed_links = mk_link_meta_array(8, a),
            .code_starts = mk_u64_array(8, a),
            .cc_links = mk_link_meta_array(8, a),
            .cd_links = mk_link_meta_array(8, a),
            .data_starts = mk_u64_array(8, a),
            .dd_links = mk_link_meta_array(8, a),
            .closure_links = mk_closure_link_array(8, a),
        },
        .gotolinks = mk_sym_sarr_assoc(8, a),
    };

    ProcDeferArray procs_to_generate = mk_proc_defer_array(4, a);
    InternalContext ictx = {
        .tape = ctx.tape,
        .target = ctx.target,
        .links = &links,
        .procs_to_generate = &procs_to_generate,
        .a = ctx.a,
        .pia = ctx.pia,
        .point = ctx.point,
        .logger = ctx.logger,
    };

    size_t out_sz = pi_size_of(*get_type(syn, ctx.tape));
    generate_entry(out_sz, ctx.target, a, ctx.point);
    generate_i(syn, a_env, ictx);
    generate_exit(out_sz, ctx.target, a, ctx.point);

    while (procs_to_generate.len != 0) {
        ProcDefer deferred = pop_proc_defer(&procs_to_generate);
        push_u64(get_pos(ctx.target.code_aux), &links.links.code_starts);
        generate_deferred_proc(deferred, a_env, ictx);
    }

    delete_address_env(a_env, a);

    // The data chunk may be moved around during code-generation via 'realloc'
    // if it needs to grow. Thus, we backlink data here, to be safe.
    // TODO (INVESTIGATE BUG): check if also backlinking code makes sense?
    for (size_t i = 0; i < links.links.ed_links.len; i++) {
        LinkMetaData link = links.links.ed_links.data[i];
        void** address_ptr = (void**) ((void*)get_instructions(ctx.target.target).data + link.source_offset);
        *address_ptr = ctx.target.data_aux->data + link.dest_offset;
    }
    for (size_t i = 0; i < links.links.cd_links.len; i++) {
        LinkMetaData link = links.links.cd_links.data[i];
        void** address_ptr = (void**) ((void*)get_instructions(ctx.target.code_aux).data + link.source_offset);
        *address_ptr = ctx.target.data_aux->data + link.dest_offset;
    }
    for (size_t i = 0; i < links.links.dd_links.len; i++) {
        LinkMetaData link = links.links.dd_links.data[i];
        void** address_ptr = (void**) ((void*)ctx.target.data_aux->data + link.source_offset);
        *address_ptr = ctx.target.data_aux->data + link.dest_offset;
    }

    return links.links;
}

void bd_generate_type_expr(SynRef syn, TypeEnv* env, CodegenContext ctx) {
    Allocator* a = ctx.a;
    AddressEnv* a_env = mk_type_address_env(env, a);
    InternalLinkData links = (InternalLinkData) {
        .links = (LinkData) {
            .external_code_links = mk_sym_sarr_amap(8, a),
            .ec_links = mk_link_meta_array(8, a),
            .ed_links = mk_link_meta_array(8, a),
            .code_starts = mk_u64_array(8, a),
            .cc_links = mk_link_meta_array(8, a),
            .cd_links = mk_link_meta_array(8, a),
            .data_starts = mk_u64_array(8, a),
            .dd_links = mk_link_meta_array(8, a),
            .closure_links = mk_closure_link_array(8, a),
        },
        .gotolinks = mk_sym_sarr_assoc(8, a),
    };

    ProcDeferArray procs_to_generate = mk_proc_defer_array(4, a);
    InternalContext ictx = {
        .tape = ctx.tape,
        .target = ctx.target,
        .links = &links,
        .procs_to_generate = &procs_to_generate,
        .a = ctx.a,
        .pia = ctx.pia,
        .point = ctx.point,
        .logger = ctx.logger,
    };

    size_t out_sz = pi_size_of(*get_type(syn, ctx.tape));
    generate_entry(out_sz, ctx.target, a, ctx.point);
    generate_i(syn, a_env, ictx);
    generate_exit(out_sz, ctx.target, a, ctx.point);

    while (procs_to_generate.len != 0) {
        ProcDefer deferred = pop_proc_defer(&procs_to_generate);
        generate_deferred_proc(deferred, a_env, ictx);
    }

    delete_address_env(a_env, a);
}

InstanceClosures bd_generate_instance_closures(Assembler *target, ClosureGenData data, Allocator* a) {
  // Return Value 
  U64Array closure_starts = mk_u64_array(data.links.len, a);

  // Utility values, used in boty
  ArenaAllocator* arena = make_arena_allocator(1024, a);
  Allocator aa = aa_to_gpa(arena);
  PiAllocator pia = convert_to_pallocator(&aa);
  ClosureLinkArray links = data.links;
  // TODO: setup an error point for codegen.
  ErrorPoint* point = NULL;

  for (size_t i = 0; i < links.len; i++) {
    push_u64(get_pos(target), &closure_starts);
    ClosureLink link = links.data[i];

    PiType* inner_type = link.inner_type;
    /**
     * Note: The *closure_type* in the link does not have the variables instantiated
     *       for appropirate types, so we substitute in.
     */
    PiType* closure_type = pi_type_subst(link.closure_type, data.type_binds, NULL, &pia, &aa);
    // Generate a call to the code segment: A polymorphic function which
    // • Accepts the types as argument (on static stack)  
    // • Accepts the 
    if (closure_type->sort == TAll) {
      panic(mv_string("Do not yet support All in instance closure generation"));
    } else {
      /**
       * What we are doing is effectively taking a funciton of type
       * (All [A] Proc [(x T₁) (y T₂) ...] T') and wrapping it for some A=T,
       * so Proc [(x T₁/[A→T]) (y T₂/[A→T]) ..] T'/[A→T]
       * 
       * Given that we are effectively generating a specialized SAllApplication,
       * if something is not explained properly here, it may be useful to
       * consult the codegen for that. In general, our process will be
       * 1. Generate the procedure prelude code. (this is a proc after all)
       * 2. Generate the SAllApplication
       *   2.1. Add 'hidden' args (R14 return val + return value pointer/destination)
       *   2.2. Add Type Args.
       *   2.3. Add Implicit Args.
       *   2.4. Add Regular Args.
       *   2.5. Proc clean-up.
       */


      /** 1.1: Prelude Code */
      build_unary_op(Push, reg(VSTACK_HEAD, sz_64), target, a, point);
      build_unary_op(Push, reg(DMEM_REGISTER, sz_64), target, a, point);
      build_unary_op(Push, reg(RBP, sz_64), target, a, point);
      build_binary_op(Mov, reg(RBP, sz_64), reg(RSP, sz_64), target, a, point);

      /** 2.1: Hidden Arguments */
      // TODO: Add appropriate assertions when in debug, to ensure this access
      //       is valid.
      AddrPiList args_to_adapt = inner_type->binder.body->proc.args;

      size_t out_size = pi_stack_size_of(*closure_type->proc.ret);
      build_binary_op(Sub, reg(RSP, sz_64), imma(out_size), target, a, point);
      build_unary_op(Push, reg(RSP, sz_64), target, a, point);
      build_unary_op(Push, reg(VSTACK_HEAD, sz_64), target, a, point);

      /** 2.2: Add Type Args */
      for (size_t i = 0; i < data.type_encodings.len; i++) {
        build_binary_op(Mov, reg(RAX, sz_64), imm64(data.type_encodings.data[i]), target, a, point);
        build_unary_op(Push, reg(RAX, sz_64), target, a, point);
      }
      /** 2.3: Implicit Ags */
      for (size_t i = 0; i < data.implicits.len; i++) {
          build_binary_op(Mov, reg(RAX, sz_64), imm64((int64_t)data.implicits.data[i]), target, a, point);
          build_unary_op(Push, reg(RAX, sz_64), target, a, point);
      }

      /** 2.4: Regular Ags */
      size_t closure_args_size = 0;
      AddrPiList desired_args = closure_type->proc.args;
      for (size_t i = 0; i < desired_args.len; i++) {
        PiType* arg = desired_args.data[i];
        size_t arg_size = pi_stack_size_of(*arg);
        closure_args_size += arg_size;
      }

      SymbolArray types = mk_symbol_array(inner_type->binder.vars.len, &aa);
      for (size_t i = 0; i < inner_type->binder.vars.len; i++) {
          // TODO (FEATURE/BUG): Add support for Higher Kinded Types where the
          // sizeof the type is dependent on the size of the argument.
          push_symbol(inner_type->binder.vars.data[i].key, &types);
      }

      // Source offset: we push 3 values. Combined with the return address, this means
      // that arguments start at 0x20. Noting that the FIRST argument starts at
      // the highest point in the stack (large pointer value), this means that
      // we start with a large value of src_offset that is gradually decreased. 
      // Note that starting with i = 1 is intentional
      size_t src_offset = 0x20;
      for (size_t i = 1; i < closure_type->proc.args.len; i++) {
          PiType* argty = closure_type->proc.args.data[i];
          src_offset += pi_stack_size_of(*argty);
      }
      for (size_t i = 0; i < args_to_adapt.len; i++) {
          PiType* argty = closure_type->proc.args.data[i];
          PiType* paramty = args_to_adapt.data[i];

          // Copy arg to current location: 
          build_binary_op(Mov, reg(RCX, sz_64), reg(RBP, sz_64), target, a, point);
          build_binary_op(Add, reg(RCX, sz_64), imm32(src_offset), target, a, point);
          size_t arg_size = pi_stack_size_of(*argty);
          if (is_variable_for(paramty, types)) {
              // As is not vaiable for us, we need to move to variable stack.
              build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), imma(arg_size), target, a, point);
              generate_monomorphic_copy(VSTACK_HEAD, RCX, arg_size, target, a, point);
              build_unary_op(Push, reg(VSTACK_HEAD, sz_64), target, a, point);
          } else {
              build_binary_op(Sub, reg(RSP, sz_64), imma(arg_size), target, a, point);
              generate_monomorphic_copy(RSP, RCX, arg_size, target, a, point);
          }
          src_offset -= pi_stack_size_of(*argty);
      }

      void* callee = data.code_segment.data + link.fn_start;
      build_binary_op(Mov, reg(RAX, sz_64), imm64((int64_t)callee), target, a, point);
      build_unary_op(Call, reg(RAX, sz_64), target, a, point);

      /**
       * 2.5 Codegen function teardown:
       * ===============================
       * + Restore old RBP & VSTACK_HEAD in registers
       * + Stash return address
       * + Copy result down stack, accounting for
       *   + Return address, old RBP & old RSP
       *   + All arguments
       * + Return to stashed address
      */

      // Storage of function output 
      size_t ret_size = pi_stack_size_of(*closure_type->proc.ret);

      // Note: R9, DMEM_REGISTER, VSTACK_HEAD, RBP were saved previously (in the prolog)
      //       RBX is for the return address, as it is non-volatile on SysV
      //       and Windows (important as stack_mode may call c code!)
      build_binary_op(Mov, reg(RBX, sz_64), rref8(RBP, 24, sz_64), target, a, point);
      build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RBP, 16, sz_64), target, a, point);
      /* TODO: This should be factored in somehow...
      if (!syn.procedure.preserve_dyn_memory) {
          build_binary_op(Mov, reg(DMEM_REGISTER, sz_64), rref8(RBP, 8, sz_64), target, a, point);
      }
      */
      build_binary_op(Mov, reg(RBP, sz_64), rref8(RBP, 0, sz_64), target, a, point);

      generate_stack_move(closure_args_size + 4 * ADDRESS_SIZE, 0, ret_size, target, a, point);

      // Pop args
      build_binary_op(Add, reg(RSP, sz_64), imm32(closure_args_size + 4 * ADDRESS_SIZE), target, a, point);

      // push return address 
      build_unary_op(Push, reg(RBX, sz_64), target, a, point);
      build_nullary_op(Ret, target, a, point);
    }
  }

  delete_arena_allocator(arena);
  return (InstanceClosures) {
    .closure_starts = closure_starts,
  };
}

static void generate_entry(size_t out_sz, Target target, Allocator *a, ErrorPoint *point) {
  // Generate as if this is a native function called as 
  // void function(void* out_mem, void* dyamic_memor, void* temp_memory, void* shadow_stack_memory)

  Assembler* ass = target.target;
  build_unary_op(Push, reg(RBP, sz_64), ass, a, point);
  build_unary_op(Push, reg(RBX, sz_64), ass, a, point);
  build_unary_op(Push, reg(RDI, sz_64), ass, a, point);
  build_unary_op(Push, reg(RSI, sz_64), ass, a, point);
  build_unary_op(Push, reg(VSTACK_BASE, sz_64), ass, a, point);
  build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
  build_unary_op(Push, reg(DVARS_REGISTER, sz_64), ass, a, point);
  build_unary_op(Push, reg(DMEM_REGISTER, sz_64), ass, a, point);

  // Push the argument onto the stack
#if ABI == SYSTEM_V_64
  if (out_sz != 0) {
    build_unary_op(Push, reg(RDI, sz_64), ass, a, point);
  }

  // Both VSTACK_HEAD and VSTACK_BASE have same value, as the variable stack has not moved
  build_binary_op(Mov, reg(VSTACK_BASE, sz_64), reg(RSI, sz_64), ass, a, point);
  build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), reg(RSI, sz_64), ass, a, point);
  build_binary_op(Mov, reg(DVARS_REGISTER, sz_64), reg(RDX, sz_64), ass, a, point);
  build_binary_op(Mov, reg(DMEM_REGISTER, sz_64), reg(RCX, sz_64), ass, a, point);
#elif ABI == WIN_64
  if (out_sz != 0) {
    build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
  }

  build_binary_op(Mov, reg(VSTACK_BASE, sz_64), reg(RDX, sz_64), ass, a, point);
  build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), reg(RDX, sz_64), ass, a, point);
  build_binary_op(Mov, reg(DVARS_REGISTER, sz_64), reg(R8, sz_64), ass, a, point);
  build_binary_op(Mov, reg(DMEM_REGISTER, sz_64), reg(R9, sz_64), ass, a, point);
#endif

  // Code generated here may assume $RBP is the base of the stack, they are
  // not aware of all the values we just pushed;
  build_binary_op(Mov, reg(RBP, sz_64), reg(RSP, sz_64), ass, a, point);
}

static void generate_exit(size_t out_sz, Target target, Allocator *a, ErrorPoint *point) {
    Assembler* ass = target.target;

#if ABI == SYSTEM_V_64
    // memcpy (dest = rdi, src = rsi, size = rdx)
    // retval = rax
    if (out_sz != 0) {
        build_binary_op(Mov, reg(RDI, sz_64), rrefa(RSP, pi_stack_align(out_sz), sz_64), ass, a, point);
        build_binary_op(Mov, reg(RSI, sz_64), reg(RSP, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RDX, sz_64), imm64((int64_t)out_sz), ass, a, point);

        build_binary_op(Mov, reg(RCX, sz_64), imm64((int64_t)&memcpy), ass, a, point);
        build_unary_op(Call, reg(RCX, sz_64), ass, a, point);
        // pop value from stack
        build_binary_op(Add, reg(RSP, sz_64), imm32(pi_stack_align(out_sz + 8)), ass, a, point);
    }

#elif ABI == WIN_64
    // memcpy (dest = rcx, src = rdx, size = r8)
    // retval = rax
    if (out_sz != 0) {
        build_binary_op(Mov, reg(RCX, sz_64), rrefa(RSP, pi_stack_align(out_sz), sz_64), ass,a, point);
        build_binary_op(Mov, reg(RDX, sz_64), reg(RSP, sz_64), ass, a, point);
        build_binary_op(Mov, reg(R8, sz_64), imm64((int64_t)out_sz), ass, a, point);
        build_binary_op(Sub, reg(RSP, sz_64), imm32(32), ass, a, point);

        build_binary_op(Mov, reg(RAX, sz_64), imm64((int64_t)&memcpy), ass, a, point);
        build_unary_op(Call, reg(RAX, sz_64), ass, a, point);
        // pop value from stack
        build_binary_op(Add, reg(RSP, sz_64), imm32(pi_stack_align(out_sz) + 32 + 8), ass, a, point);
    }
#else
#error "Unknown calling convention"
#endif

    build_binary_op(Mov, reg(RAX, sz_64), reg(R14, sz_64), ass, a, point);

    build_unary_op(Pop, reg(DMEM_REGISTER, sz_64), ass, a, point);
    build_unary_op(Pop, reg(DVARS_REGISTER, sz_64), ass, a, point);
    build_unary_op(Pop, reg(VSTACK_HEAD, sz_64), ass, a, point);
    build_unary_op(Pop, reg(VSTACK_BASE, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RSI, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RDI, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RBX, sz_64), ass, a, point);
    build_unary_op(Pop, reg(RBP, sz_64), ass, a, point);

    // Return
    build_nullary_op(Ret, ass, a, point);
}

void generate_i(SynRef ref, AddressEnv* env, InternalContext ictx) {
#ifdef DEBUG_ASSERT
    int64_t old_head = get_stack_head(env);
#endif
    ErrorPoint* point = ictx.point;
    Allocator* a = ictx.a;
    Target target = ictx.target;
    InternalLinkData* links = ictx.links;
    Syntax syn = get_syntax(ref, ictx.tape);
    PiType* type = get_type(ref, ictx.tape);

    Assembler* ass = target.target;
    switch (syn.type) {
    case SLitUntypedIntegral:
        panic(mv_string("Cannot generate monomorphic code for untyped integral!"));
    case SLitTypedIntegral: {
        // Does it fit into 32 bits?
        if (syn.integral.value >= 0x80000000) 
            throw_error(point, mv_cstr_doc("Codegen: Literals must fit into less than 32 bits", a));

        int32_t immediate = (int32_t)syn.integral.value;
        build_unary_op(Push, imm32(immediate), ass, a, point);
        data_stack_grow(env, pi_stack_size_of(*type));
        break;
    }
    case SLitUntypedFloating: 
        panic(mv_string("Cannot generate monomorphic code for untyped floating!"));
    case SLitTypedFloating: {
        PiType* prim_ty = strip_type(type);
        if (prim_ty->prim == Float_32) {
            float f = syn.floating.value;
            void* raw = &f;
            int32_t immediate = *(int32_t*)raw;
            build_unary_op(Push, imm32(immediate), ass, a, point);
            data_stack_grow(env, pi_stack_size_of(*type));
        }
        else if (prim_ty->prim == Float_64) {
            void* raw = &syn.floating.value;
            int64_t immediate = *(int64_t*)raw;
            build_binary_op(Mov, reg(RAX,sz_64), imm64(immediate), ass, a, point);
            build_unary_op(Push, reg(RAX,sz_64), ass, a, point);
            data_stack_grow(env, pi_stack_size_of(*type));
        } else {
            panic(mv_string("Floating literal has non-float type!"));
        }
        break;
    }
    case SLitBool: {
        int8_t immediate = syn.boolean;
        build_unary_op(Push, imm8(immediate), ass, a, point);
        data_stack_grow(env, pi_stack_size_of(*type));
        break;
    }
    case SLitUnit: 
        break;
    case SLitString: {
        String immediate = syn.string; 
        if (immediate.memsize > UINT32_MAX) 
            throw_error(point, mv_cstr_doc("Codegen: String literal length must fit into less than 32 bits", a));

        // Push the u8
        AsmResult out = build_binary_op(Mov, reg(RAX, sz_64), imm64(0), ass, a, point);

        // Backlink the data & copy the bytes into the data-segment.
        backlink_data(target, out.backlink, links);
        push_u64(target.data_aux->len, &links->links.data_starts);
        add_u8_chunk(immediate.bytes, immediate.memsize, target.data_aux);

        build_unary_op(Push, imm32(immediate.memsize), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);

        data_stack_grow(env, pi_stack_size_of(*type));
        break;
    }
    case SVariable:
    case SAbsVariable: {
        // Lookup the variable in the assembly envionrment
        AddressEntry e = (syn.type == SVariable)
            ? address_env_lookup(syn.variable, env)
            : address_abs_lookup(syn.abvar, env);
        switch (e.type) {
        case ALocalDirect: {
            // Copy to the current level 
            size_t size = pi_size_of(*type);
            size_t stack_size = pi_stack_align(size);
            data_stack_grow(env, stack_size);
            build_binary_op(Sub, reg(RSP, sz_64), imm32(stack_size), ass, a, point);
            // TODO: LEA
            build_binary_op(Mov, reg(R11, sz_64), reg(RBP, sz_64), ass, a, point);
            build_binary_op(Add, reg(R11, sz_64), imm32(e.stack_offset), ass, a, point);
            generate_monomorphic_copy(RSP, R11, size, ass, a, point);
            break;
        }
        case ALocalIndexed: {
            // First, we need the size of the variable & allocate space for it on the stack
            // ------------------------------------------------------------------------------------------
            // Store stack size in R9
            generate_stack_size_of(R9, type, env, ass, a, point);
            build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(R9, sz_64), ass, a, point);
            build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);

            // Next, find the source location on the variable stack
            // ------------------------------
            build_binary_op(Mov, reg(R8, sz_64), rref8(RBP, e.stack_offset, sz_64), ass, a, point);

            // Finally, move the value from the source to the stack head
            generate_poly_move(reg(VSTACK_HEAD, sz_64), reg(R8, sz_64), reg(R9, sz_64), ass, a, point);
            break;
        }
        case ACodeOffset: {
            void* fn_address = get_instructions(target.code_aux).data;
            fn_address += e.code_offset;
            AsmResult out = build_binary_op(Mov, reg(R9, sz_64), imm64((uint64_t)fn_address), ass, a, point);
            LinkMetaData link = (LinkMetaData) {
                .source_offset = out.backlink,
                .dest_offset = e.code_offset,
            };
            push_link_meta(link, &links->links.cc_links);
            build_unary_op(Push, reg(R9, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);
            break;
        }
        case ATypeVar: {
            gen_mk_type_var(syn.variable, ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);
            break;
        }
        case AGlobal: {
            PiType indistinct_type = *strip_type(type);

            // Procedures (inc. polymorphic procedures), Types are passed by reference (i.e. they are addresses). 
            // Dynamic Vars and instances pby value, but are guaranteed to take up 64 bits.
            if (indistinct_type.sort == TProc || indistinct_type.sort == TAll
                || indistinct_type.sort == TType || indistinct_type.sort == TKind || indistinct_type.sort == TSort
                || indistinct_type.sort == TDynamic || indistinct_type.sort == TTraitInstance) {
                uint64_t value = indistinct_type.sort == TType ? (uint64_t)e.value : *(uint64_t*)e.value;
                if (is_sort_or_kind(indistinct_type)) {
                    value = (uint64_t)e.value;
                }
                AsmResult out = build_binary_op(Mov, reg(R9, sz_64), imm64(value), ass, a, point);

                if (syn.type == SVariable) {
                    // TODO (BUG): determine how to backlink against an absolute varable
                    backlink_global(target, syn.variable, out.backlink, links, a);
                }
                build_unary_op(Push, reg(R9, sz_64), ass, a, point);

            // Primitives are (currently) all <= 64 bits, but may treating them
            // as 64-bits may overflow a allocated portion of memory, so we must
            // be more careful here.
            } else if (indistinct_type.sort == TPrim) {
                size_t prim_size = pi_size_of(indistinct_type);
                AsmResult out;
                /* if (prim_size == 0) { */
                /*     // Do nothing, unit value */
                /* } else */
                if (prim_size == 1) {
                    out = build_binary_op(Mov, reg(R9, sz_64), imm64(*(uint8_t*)e.value), ass, a, point);
                } else if (prim_size == 2) {
                    out = build_binary_op(Mov, reg(R9, sz_64), imm64(*(uint16_t*)e.value), ass, a, point);
                } else if (prim_size == 4) {
                    out = build_binary_op(Mov, reg(R9, sz_64), imm64(*(uint32_t*)e.value), ass, a, point);
                } else if (prim_size == 8) {
                    out = build_binary_op(Mov, reg(R9, sz_64), imm64(*(uint64_t*)e.value), ass, a, point);
                } else {
                    panic(mv_string("Codegen expects globals bound to primitives to have size 1, 2, 4 or 8."));
                }
                backlink_global(target, syn.variable, out.backlink, links, a);
                build_unary_op(Push, reg(R9, sz_64), ass, a, point);

            // Structs and Enums are passed by value, and have variable size.
            } else if (indistinct_type.sort == TTile
                       || indistinct_type.sort == TStruct
                       || indistinct_type.sort == TEnum
                       || indistinct_type.sort == TSealed) {
                size_t value_size = pi_size_of(indistinct_type);
                size_t stack_size = pi_stack_align(value_size);
                AsmResult out = build_binary_op(Mov, reg(RCX, sz_64), imm64((uint64_t)e.value), ass, a, point);
                if (syn.type == SVariable) {
                    // TODO (BUG): determine how to backlink against an absolute varable
                    backlink_global(target, syn.variable, out.backlink, links, a);
                }

                // Allocate space on the stack for composite type (struct/enum)
                build_binary_op(Sub, reg(RSP, sz_64), imm32(stack_size), ass, a, point);

                generate_monomorphic_copy(RSP, RCX, value_size, ass, a, point);
            } else {
                PtrArray nodes = mk_ptr_array(3, a);
                push_ptr(mk_cstr_doc("Codegen: Global var '", a), &nodes);
                push_ptr(mv_str_doc(view_symbol_string(syn.variable), a), &nodes);
                push_ptr(mk_cstr_doc("' has unsupported sort.", a), &nodes);
                throw_error(point, mv_cat_doc(nodes, a));
            }
            data_stack_grow(env, pi_stack_size_of(indistinct_type));
            break;
        }
        case ANotFound: {
            PtrArray nodes = mk_ptr_array(2, a);
            push_ptr(mv_cstr_doc("Couldn't find variable during codegen: ", a), &nodes);
            push_ptr(mk_str_doc(view_symbol_string(syn.variable), a), &nodes);
            throw_error(point, mv_sep_doc(nodes, a));
            break;
        }
        case ATooManyLocals:
            throw_error(point, mk_cstr_doc("Too Many Local variables!", a));
            break;
        }
        break;
    }
    case SProcedure: {
        // Generate procedure value (push the address onto the stack)
        AsmResult out = build_binary_op(Mov, reg(RAX, sz_64), imm64(0), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        ProcDefer to_generate = {
          .proc = ref,
          .backlink_from = target.target,
          .backlink = out.backlink,
          .in_poly_instance = false
        };
        if (in_poly_instance(env)) {
            to_generate.in_poly_instance = true;
            to_generate.instance_args = get_instance_implicits(env);
        }
        push_proc_defer(to_generate, ictx.procs_to_generate);
        break;
    }
    case SAll: {
        void* all_address = get_instructions(target.code_aux).data;
        all_address += get_instructions(target.code_aux).len;

        // Generate procedure value (push the address onto the stack)
        AsmResult out = build_binary_op(Mov, reg(RAX, sz_64), imm64((uint64_t)all_address), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);

        ProcDefer to_generate = {
          .proc = ref,
          .backlink_from = target.target,
          .backlink = out.backlink,
          .in_poly_instance = false
        };
        if (in_poly_instance(env)) {
            to_generate.in_poly_instance = true;
            to_generate.instance_args = get_instance_implicits(env);
        }
        push_proc_defer(to_generate, ictx.procs_to_generate);
        break;
    }
    case SMacro:
        generate_i(syn.transformer, env, ictx);
        break;
    case SApplication: 
        if (get_type(syn.application.function, ictx.tape)->sort == TProc) {
            // Generate the arguments
            bool variable_args = false;
            int64_t arg_base = get_stack_head(env);
            for (size_t i = 0; i < syn.application.implicits.len; i++) {
                SynRef arg = syn.application.implicits.data[i];
                variable_args |= is_variable_in(get_type(arg, ictx.tape), env);
                generate_i(arg, env, ictx);
            }
            for (size_t i = 0; i < syn.application.args.len; i++) {
                SynRef arg = syn.application.args.data[i];
                variable_args |= is_variable_in(get_type(arg, ictx.tape), env);
                generate_i(arg, env, ictx);
            }

            if (!variable_args) {
                // Calculate size to pop
                size_t pop_sz = ADDRESS_SIZE;
                for (size_t i = 0; i < syn.application.implicits.len; i++) {
                    PiType* aty = get_type(syn.application.implicits.data[i], ictx.tape);
                    pop_sz += pi_stack_size_of(*aty);
                }
                for (size_t i = 0; i < syn.application.args.len; i++) {
                    PiType* aty = get_type(syn.application.args.data[i], ictx.tape);
                    pop_sz += pi_stack_size_of(*aty);
                }
                // This will push a function pointer onto the stack
                generate_i(syn.application.function, env, ictx);
        
                // Regular Function Call
                // Pop the function into RCX; call the function
                build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
                build_unary_op(Call, reg(RCX, sz_64), ass, a, point);
                data_stack_shrink(env, pop_sz);
                if (is_variable_in(type, env)) {
                    // Move value from data to 'variable' stack.
                    panic(mv_string("not implemented: variable return from static function in poly code."));
                } else {
                    data_stack_grow(env, pi_stack_size_of(*type));
                }
            } else {
                generate_i(syn.application.function, env, ictx);

                size_t args_size = 0;
                // Move variable args from the data stack to the variable stack
                for (size_t i = 0; i < syn.application.implicits.len; i++) {
                    PiType* aty = get_type(syn.application.implicits.data[i], ictx.tape);
                    if (is_variable_in(aty, env)) {

                        // Unfold argument onto data-stack
                        args_size += ADDRESS_SIZE;
                        generate_stack_size_of(RAX, aty, env, ass, a, point);
                        build_binary_op(Sub, reg(RSP, sz_64), reg(RAX, sz_64), ass, a, point);
                        generate_poly_copy_from_base(0, arg_base - args_size, reg(RAX, sz_64), ass, a, point);
                    } else {

                        // Copy down From Above
                        size_t argsz = pi_stack_size_of(*aty);
                        args_size += argsz;
                        build_binary_op(Sub, reg(RSP, sz_64), imma(argsz), ass, a, point);
                        generate_stack_copy_from_base(0, arg_base - args_size, argsz, ass, a, point);
                    }
                }
                for (size_t i = 0; i < syn.application.args.len; i++) {
                    PiType* aty = get_type(syn.application.args.data[i], ictx.tape);
                    if (is_variable_in(aty, env)) {

                        // Unfold argument onto data-stack
                        args_size += ADDRESS_SIZE;;
                        generate_stack_size_of(RAX, aty, env, ass, a, point);
                        build_binary_op(Sub, reg(RSP, sz_64), reg(RAX, sz_64), ass, a, point);
                        build_binary_op(Mov, reg(RDX, sz_64), rrefa(RBP, arg_base - args_size, sz_64), ass, a, point);
                        generate_poly_move(reg(RSP, sz_64), reg(RDX, sz_64), reg(RAX, sz_64), ass, a, point);
                    } else {

                        // Copy down From Above
                        size_t argsz = pi_stack_size_of(*aty);
                        args_size += argsz;
                        build_binary_op(Sub, reg(RSP, sz_64), imma(argsz), ass, a, point);
                        generate_stack_copy_from_base(0, arg_base - args_size, argsz, ass, a, point);
                    }
                }
                // Account for the function
                args_size += ADDRESS_SIZE;
                
                // Copy down the function itself & call
                // TODO (BUG!!): This is returning 0x0 for division
                build_binary_op(Mov, reg(RCX, sz_64), rrefa(RBP, arg_base - args_size, sz_64), ass, a, point);
                build_unary_op(Call, reg(RCX, sz_64), ass, a, point);
                data_stack_shrink(env, args_size);

                if (is_variable_in(type, env)) {
                    // Move value from data to 'variable' stack.
                    generate_stack_size_of(RAX, type, env, ass, a, point);
                    build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
                    build_binary_op(Mov, reg(R9, sz_64), reg(RSP, sz_64), ass, a, point);
                    build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
                    generate_poly_move(reg(VSTACK_HEAD, sz_64), reg(R9, sz_64), reg(RAX, sz_64), ass, a, point);

                    build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
                    build_binary_op(Add, reg(RSP, sz_64), imma(args_size), ass, a, point);
                    build_binary_op(Add, reg(RSP, sz_64), reg(RAX, sz_64), ass, a, point);
                    build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
                    data_stack_grow(env, ADDRESS_SIZE);
                } else {
                    // Regular move up the data-stack
                    size_t out_sz = pi_stack_size_of(*type);
                    generate_stack_move(args_size, 0, out_sz, ass, a, point);
                    build_binary_op(Add, reg(RSP, sz_64), imma(args_size), ass, a, point);
                    data_stack_grow(env, pi_stack_size_of(*type));
                }
            }
        } else {
            size_t args_size = 0;
            for (size_t i = 0; i < syn.application.args.len; i++) {
                SynRef arg = syn.application.args.data[i];
                args_size += pi_stack_size_of(*get_type(arg, ictx.tape));
                generate_i(arg, env, ictx);
            }

            // push the type onto the stack:
            generate_i(syn.application.function, env, ictx);

            gen_mk_family_app(syn.application.args.len, ass, a, point);
            // Update for popping all values off the stack (also the function itself)
            data_stack_shrink(env, args_size + ADDRESS_SIZE);

            // Update as pushed the final value onto the stac
            data_stack_grow(env, pi_stack_size_of(*type));
        }
        break;
    case SAllApplication: {
      /**
       * Polymorphic Funcall:
       * ====================
       * Polymorphic function calls are complex because they have to consider:
       *  - How to pass/return return values
       *  - Whether any given argument is static or dynamic for us (the caller)
       *  - Whether any given argument is static or dynamic for the callee
       * 
       *  We address return values quite simply: all (polymorphic) functions
       *  have a hidden first argument that is a pointer to some allocated
       *  space (either on the dynamic or static stack) that they write the
       *  result to.
       *  Note that we ALSO need to pass the value that the stack head (R14)
       *  should have when the function returns, as otherwise it would have to
       *  dynamically generate the size of + pop all variable arguments.
       */ 
      int64_t arg_base;
      bool caller_varstack = is_variable_in(type, env);
      if (caller_varstack) {
        generate_stack_size_of(RAX, type, env, ass, a, point);
        build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
        build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);

        data_stack_grow(env, ADDRESS_SIZE);
        arg_base = get_stack_head(env);
        
        build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
        build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
        data_stack_grow(env, 2 * ADDRESS_SIZE);
      } else {
        size_t size = pi_stack_size_of(*type);
        build_binary_op(Sub, reg(RSP, sz_64), imma(size), ass, a, point);

        data_stack_grow(env, size);
        arg_base = get_stack_head(env);

        build_unary_op(Push, reg(RSP, sz_64), ass, a, point);
        build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
        data_stack_grow(env, 2 * ADDRESS_SIZE);
      }

      /**
       * The static argument size starts at ADDRESS_SIZE because we pushed
       * the Pointer to where we want the value returned on the stack. In
       * the case of the callee's argument being dynamic, we pushed it
       * twice, as the first pointer what we want to be on the stack once
       * the function has finished running, while the second is the argument
       * to the function.
       */
      size_t static_arg_size = 2 * ADDRESS_SIZE;

      SymAddrPiAMap type_vars = get_type(syn.all_application.function, ictx.tape)->binder.vars;
      SymbolArray ctype_vars = mk_symbol_array(type_vars.len, a);
      for (size_t i = 0; i < type_vars.len; i++) {
          push_symbol(type_vars.data[i].key, &ctype_vars);
      }
      for (size_t i = 0; i < syn.all_application.types.len; i++) {
          PiType* type = get_syntax(syn.all_application.types.data[i], ictx.tape).type_val;
          generate_pi_type(type, env, ass, a, point);
          static_arg_size += ADDRESS_SIZE;
      }

      bool mismatch_variable_args = false;
      PiType* fn_ty = strip_type(get_type(syn.all_application.function, ictx.tape));
      if (fn_ty->sort == TAll) { fn_ty = fn_ty->binder.body; }

      for (size_t i = 0; i < syn.all_application.implicits.len; i++) {
        SynRef arg = syn.all_application.implicits.data[i];
        PiType* paramty = fn_ty->proc.implicits.data[i];
        PiType* argty = get_type(arg, ictx.tape);
            
        generate_i(arg, env, ictx);

        // TODO: (simplification) aren't implicits always non-variable, as
        // they MUST be TraitInstance, which have fixed size?

        // The argument is variable for for the callee
        if (is_variable_for(paramty, ctype_vars)) {
          // Is it also variable in our context?
          // if not, we need to move to variable stack, otherwise can keep here.
          static_arg_size += ADDRESS_SIZE;
          if (!is_variable_in(argty, env)) {
            size_t arg_size = pi_stack_size_of(*argty);
            build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), imma(arg_size), ass, a, point);
            generate_monomorphic_copy(VSTACK_HEAD, RSP, arg_size, ass, a, point);
            build_binary_op(Add, reg(RSP, sz_64), imma(arg_size), ass, a, point);
            build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);

            data_stack_shrink(env, arg_size);
            data_stack_grow(env, ADDRESS_SIZE);

          }
        } else {
          mismatch_variable_args |= is_variable_in(argty, env);
          static_arg_size += is_variable_in(argty, env) ? ADDRESS_SIZE : pi_stack_size_of(*argty);
        }
      }

      for (size_t i = 0; i < syn.all_application.args.len; i++) {
        SynRef arg = syn.all_application.args.data[i];
        PiType* paramty = fn_ty->proc.args.data[i];
        PiType* argty = get_type(arg, ictx.tape);
        generate_i(arg, env, ictx);

        // The argument is variable for for the callee
        if (is_variable_for(paramty, ctype_vars)) {
          // Is it also variable in our context?
          // if not, we need to move to variable stack, otherwise can keep here.
          static_arg_size += ADDRESS_SIZE;
          if (!is_variable_in(argty, env)) {
            size_t arg_size = pi_stack_size_of(*argty);
            build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), imma(arg_size), ass, a, point);
            generate_monomorphic_copy(VSTACK_HEAD, RSP, arg_size, ass, a, point);
            build_binary_op(Add, reg(RSP, sz_64), imma(arg_size), ass, a, point);
            build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);

            data_stack_shrink(env, arg_size);
            data_stack_grow(env, ADDRESS_SIZE);
          }
        } else {
          mismatch_variable_args |= is_variable_in(argty, env);
          static_arg_size += is_variable_in(argty, env) ? ADDRESS_SIZE : pi_stack_size_of(*argty);
        }
      }
      generate_i(syn.all_application.function, env, ictx);
      static_arg_size += ADDRESS_SIZE;

      if (!mismatch_variable_args) {
        build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
        build_unary_op(Call, reg(RCX, sz_64), ass, a, point);
        data_stack_shrink(env, static_arg_size);
        /** Note: no cleanup because the first argument to the proc is the
            output destination. */
      } else {
        /**
         * This case is somewhat awkward, but means we are calling a function
         * where the function we are generating a call to knows the size of
         * some arguments, BUT we do not (they are on our varstack, but the
         * callee is expecting them on the static stack)
         *  
         * To call this function, we well need to copy the arguments down and
         * expand any that are on our varstack. This means we will not know the
         * value of $RSP - $RBP, and, as such, the destination of our copies
         * will be relative $RSP, but the source will be relative to $RBP
         */

        // Step 1: Copy the output destination pointer and the final $R14 value down
        //         The stack.
        size_t args_size = 0;
        args_size += 2 * ADDRESS_SIZE;
        build_binary_op(Sub, reg(RSP, sz_64), imma(2 * ADDRESS_SIZE), ass, a, point);
        generate_stack_copy_from_base(0, arg_base - args_size, 2 * ADDRESS_SIZE, ass, a, point);

        // Move the types from above 
        for (size_t i = 0; i < syn.all_application.types.len; i++) {
            size_t argsz = REGISTER_SIZE;
            args_size += argsz;
            build_binary_op(Sub, reg(RSP, sz_64), imma(argsz), ass, a, point);
            generate_stack_copy_from_base(0, arg_base - args_size, argsz, ass, a, point);
        }

        // Move implicits down
        for (size_t i = 0; i < syn.all_application.implicits.len; i++) {
          PiType* aty = get_type(syn.all_application.implicits.data[i], ictx.tape);
          PiType* paramty = fn_ty->proc.implicits.data[i];
          if (is_variable_in(aty, env) && !is_variable_for(paramty, ctype_vars)) {
            // There is a mismatch AND it is static for the callee

            // Unfold argument onto data-stack
            args_size += ADDRESS_SIZE;
            generate_stack_size_of(RAX, aty, env, ass, a, point);
            build_binary_op(Sub, reg(RSP, sz_64), reg(RAX, sz_64), ass, a, point);
            build_binary_op(Mov, reg(RDX, sz_64), rrefa(RBP, arg_base - args_size, sz_64), ass, a, point);
            generate_poly_move(reg(RSP, sz_64), reg(RDX, sz_64), reg(RAX, sz_64), ass, a, point);
          } else {
            // There is either no mismatch, or it is static for us + variable
            // for the callee, which we already dealt with at argument
            // generation time.

            // Copy down From Above
            size_t argsz = is_variable_for(paramty, ctype_vars) ? ADDRESS_SIZE : pi_stack_size_of(*aty);
            args_size += argsz;
            build_binary_op(Sub, reg(RSP, sz_64), imma(argsz), ass, a, point);
            generate_stack_copy_from_base(0, arg_base - args_size, argsz, ass, a, point);
          }
        }
        for (size_t i = 0; i < syn.all_application.args.len; i++) {
          PiType* aty = get_type(syn.all_application.args.data[i], ictx.tape);
          PiType* paramty = fn_ty->proc.args.data[i];
          if (is_variable_in(aty, env) && !is_variable_for(paramty, ctype_vars)) {
            // There is a mismatch AND it is static for the callee

            // Unfold argument onto data-stack
            args_size += ADDRESS_SIZE;
            generate_stack_size_of(RAX, aty, env, ass, a, point);
            build_binary_op(Sub, reg(RSP, sz_64), reg(RAX, sz_64), ass, a, point);
            build_binary_op(Mov, reg(RDX, sz_64), rrefa(RBP, arg_base - args_size, sz_64), ass, a, point);
            generate_poly_move(reg(RSP, sz_64), reg(RDX, sz_64), reg(RAX, sz_64), ass, a, point);
          } else {
            // There is either no mismatch, or it is static for us + variable
            // for the callee, which we already dealt with at argument
            // generation time.

            // Copy down From Above
            size_t argsz = is_variable_for(paramty, ctype_vars) ? ADDRESS_SIZE : pi_stack_size_of(*aty);
            args_size += argsz;
            build_binary_op(Sub, reg(RSP, sz_64), imma(argsz), ass, a, point);
            generate_stack_copy_from_base(0, arg_base - args_size, argsz, ass, a, point);
          }
        }
        // Account for the function
        args_size += ADDRESS_SIZE;
                
        // Copy down the function itself & call
        build_binary_op(Mov, reg(RCX, sz_64), rrefa(RBP, arg_base - args_size, sz_64), ass, a, point);
        build_unary_op(Call, reg(RCX, sz_64), ass, a, point);
        build_binary_op(Add, reg(RSP, sz_64), imma(args_size), ass, a, point);

        data_stack_shrink(env, args_size);
      }

      break;
    }
    case SSeal: {
        // Generating a sealed type is relatively simple: 
        // 1. Generate the underlying value
        // 2. Generate the types (in reverse order)
        // This will naturally place a seal on the stack, which is effectively 
        // a struct prepended by the sealed type descriptors.
        if (is_variable_in(get_type(syn.seal.body, ictx.tape), env)) {
            not_implemented(mv_string("Polymorphic seal"));
        } else {
            generate_i(syn.seal.body, env, ictx);
            if (syn.seal.implicits.len > 0)
                not_implemented(mv_string("Codegen for Seal with implicits"));
            for (size_t i = 0; i < syn.seal.types.len; i++) {
                size_t idx = syn.seal.types.len - (i + 1);
                PiType* type = get_syntax(syn.seal.types.data[idx], ictx.tape).type_val;
                generate_pi_type(type, env, ass, a, point);
            }
        }
        break; 
    }
    case SUnseal: {
        // Generate sealed type, then bind types/values, and finally generate
        // code for body. As with any binding expression, resultant value must
        // then be copied up the stack.
        if (is_variable_in(get_type(syn.unseal.sealed, ictx.tape), env)) {
            not_implemented(mv_string("Polymorphic unseal"));
        } else {
            generate_i(syn.unseal.sealed, env, ictx);
            if (syn.unseal.implicits.len > 0)
                not_implemented(mv_string("Codegen for Unseal with implicits"));

            size_t offset = 0; 
            for (size_t i = 0; i < syn.unseal.types.len; i++) {
                address_bind_relative_type(syn.unseal.types.data[i], offset, env);
                offset += REGISTER_SIZE;
            }
            address_bind_relative(syn.unseal.binder, offset, env);
            generate_i(syn.unseal.body, env, ictx);
            address_pop(env);
            address_pop_n_types(syn.unseal.types.len + 1, env);

            // Finally, copy the resultant value (body) up the stack.
            size_t mv_size = pi_stack_size_of(*get_type(syn.unseal.sealed, ictx.tape));
            if (is_variable_in(get_type(syn.unseal.body, ictx.tape), env)) {
                build_unary_op(Pop, reg(RAX, sz_64),  ass, a, point);
                build_binary_op(Add, reg(RSP, sz_64), imm32(mv_size), ass, a, point);
                build_unary_op(Push, reg(RAX, sz_64),  ass, a, point);
                data_stack_shrink(env, mv_size);
            } else {
                size_t data_sz = pi_stack_size_of(*get_type(syn.unseal.body, ictx.tape));
                generate_stack_move(mv_size, 0, data_sz, ass, a, point);
                build_binary_op(Add, reg(RSP, sz_64), imm32(mv_size), ass, a, point);
                data_stack_shrink(env, mv_size);
            }
        }
        break; 
    }
    case STile: {
        // TODO: account for SIMD stuff (alignment, registers, etc.)
        if (is_variable_in(type, env)) {
            PiType* array_type = strip_type(type);
            PiType* elt_type = strip_type(array_type->tile.element);
            // Size
            generate_size_of(RAX, elt_type, env, ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, REGISTER_SIZE);

            // Align
            generate_align_of(RAX, elt_type, env, ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, REGISTER_SIZE);

            // Align size to element alignment
            build_binary_op(Mov, reg(R8, sz_64), rref8(RSP, 8, sz_64), ass, a, point);
            build_binary_op(Mov, reg(R9, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
            generate_align_to(R8, R9, ass, a, point);
            build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(R8, sz_64), ass, a, point);

            // TODO (BUG UB): ensure downcast is correct!
            // TODO (EFFICIENCY) add support for mov reg, imm8 and then
            //                   downgrade this frim i32 to i8.
            build_binary_op(Mov, reg(R9, sz_64), imm32(ADDRESS_SIZE), ass, a, point);
            build_binary_op(Mov, reg(R8, sz_64), rref8(RSP, 8, sz_64), ass, a, point);
            generate_align_to(R8, R9, ass, a, point);
            build_binary_op(Mov, rref8(RSP, 8, sz_64), reg(R8, sz_64), ass, a, point);

            uint64_t len = total_arr_len(array_type->tile.dimensions);
            build_binary_op(Mov, reg(RAX, sz_64), imm32(len), ass, a, point);
            build_unary_op(Mul, rref8(RSP, 8, sz_64), ass, a, point);

            build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
            build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
            build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
            data_stack_grow(env, 2*REGISTER_SIZE);

            // Current Relevant state:
            // [RSP+24] : Element Stack Size
            // [RSP+16] : Element Aligned Size
            // [RSP+8]  : Pointer to array on variable stack
            // [RSP]    : Pointer to current target on variable stack
            //
            // RAX : Array stack size
            // -------------------------------------
            // Next step: generate each element, copy it onto the stack
            // 

            for (size_t i = 0; i < syn.array.elements.len; i++) {
                generate_i(syn.array.elements.data[i], env, ictx);
                build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
                data_stack_shrink(env, ADDRESS_SIZE);

                // TODO: elements may be static (when we may have variadic arrays)! double-check!
                build_binary_op(Mov, reg(R8, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
                build_binary_op(Mov, reg(RAX, sz_64), rref8(RSP, 24, sz_64), ass, a, point);
                generate_poly_move(reg(R8, sz_64), reg(R9, sz_64), reg(RAX, sz_64), ass, a, point);

                // Incerment index
                build_binary_op(Mov, reg(RAX, sz_64), rref8(RSP, 16, sz_64), ass, a, point);
                build_binary_op(Add, rref8(RSP, 0, sz_64), reg(RAX, sz_64), ass, a, point);

                // Pop value from variable stack
                build_binary_op(Mov, reg(R8, sz_64), rref8(RSP, 24, sz_64), ass, a, point);
                build_binary_op(Add, reg(VSTACK_HEAD, sz_64), reg(R8, sz_64), ass, a, point);
            }

            // Current Relevant state:
            // [RSP+24] : Element Stack Size
            // [RSP+16] : Element Aligned Size
            // [RSP+8]  : Pointer to array on variable stack
            // [RSP]    : Pointer to current target on variable stack
            // ------------------------------------------------------
            // Next step: move RSP+8 -> RSP +24, pop 3 elements from stack
            build_binary_op(Mov, reg(R8, sz_64), rref8(RSP, 8, sz_64), ass, a, point);
            build_binary_op(Mov, rref8(RSP, 24, sz_64), reg(R8, sz_64), ass, a, point);
            build_binary_op(Add, reg(RSP, sz_64), imm8(3*REGISTER_SIZE), ass, a, point);

            data_stack_shrink(env, 3*REGISTER_SIZE);
        } else {
            PiType* array_type = strip_type(type);
            size_t stack_size = pi_stack_size_of(*array_type);
            build_binary_op(Sub, reg(RSP, sz_64), imm32(stack_size), ass, a, point);
            data_stack_grow(env, stack_size);

            size_t dest_offset = 0;
            size_t elt_size = pi_size_of(*array_type->tile.element);
            size_t elt_offset = pi_size_align(elt_size, pi_align_of(*array_type->tile.element));
            size_t elt_stack_size = pi_stack_align(elt_size);
            for (size_t i = 0; i < syn.array.elements.len; i++) {
                generate_i(syn.array.elements.data[i], env, ictx);
                generate_stack_move(dest_offset + elt_stack_size, 0, elt_size, ass, a, point);
                build_binary_op(Add, reg(RSP, sz_64), imm32(elt_stack_size), ass, a, point);
                data_stack_shrink(env, elt_stack_size);
                dest_offset += elt_offset;
            }
        }
        break;
    }
    case STileElt: {
        if (is_variable_in(type, env)) {
            PiType* val_type = strip_type(type);
            PiType* array_type = strip_type(get_type(syn.array_elt.array, ictx.tape));
            
            // Store element size on stack
            generate_size_of(R8, val_type, env, ass, a, point);
            build_unary_op(Push, reg(R8, sz_64), ass, a, point);

            // Store element aligned size on stack (x2)
            generate_align_of(R9, val_type, env, ass, a, point);
            build_binary_op(Mov, reg(R8, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
            generate_align_to(R8, R9, ass, a, point);
            build_unary_op(Push, reg(R8, sz_64), ass, a, point);
            build_unary_op(Push, reg(R8, sz_64), ass, a, point);

            // Store element stack size on stack
            build_binary_op(Mov, reg(R9, sz_64), imm32(REGISTER_SIZE), ass, a, point);
            generate_align_to(R8, R9, ass, a, point);
            build_unary_op(Push, reg(R8, sz_64), ass, a, point);

            // Reserve space for element (return value) on dynamic stack, and
            // overwrite raw element size with it
            build_binary_op(Sub, reg(R14, sz_64), reg(R8, sz_64), ass, a, point);
            build_binary_op(Mov, rref8(RSP, 24, sz_64), reg(R14, sz_64), ass, a, point);

            data_stack_grow(env, 4 * REGISTER_SIZE);

            // [RSP + 24] : Return Value
            // [RSP + 16] : Aligned Element size
            // [RSP + 8]  : Aligned Element size
            // [RSP]      : Stack Element Size 
            // ----------------------------------------

            for (size_t i = 0; i < syn.array_elt.index.len; i++) {
                generate_i(syn.array_elt.index.data[i], env, ictx);
            }


            size_t g_offset = syn.array_elt.index.len * REGISTER_SIZE;
            // [RSP + 24 + g_offest] : Return value
            // [RSP + 16 + g_offest] : Block size
            // [RSP + 8 + g_offest]  : Aligned Element size
            // [RSP + g_offest]      : Stack Element size
            // .... <index>
            // ----------------------------------------

            // Keep the desired memory offset in RBX
            build_binary_op(Mov, reg(RBX, sz_64), imm32(0), ass, a, point);
            for (size_t i = 0; i < syn.array_elt.index.len; i++) {
                g_offset -= REGISTER_SIZE;
                size_t block_size_offset = g_offset + 16;

                // Calculate the source offset contributed by this part of the array from the start
                build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
                build_binary_op(Mov, reg(RDX, sz_64), imm32(0), ass, a, point);
                build_binary_op(Mov, reg(RCX, sz_64), rref8(RSP, block_size_offset, sz_64), ass, a, point);
                build_unary_op(Mul, reg(RCX, sz_64), ass, a, point);
                build_binary_op(Add, reg(RBX, sz_64), reg(RAX, sz_64), ass, a, point);

                // Multiply block size
                build_binary_op(Mov, reg(RCX, sz_64), rref8(RSP, block_size_offset, sz_64), ass, a, point);
                build_binary_op(Mov, reg(RAX, sz_64), imm32(array_type->tile.dimensions.data[syn.array_elt.index.len - (i + 1)].val), ass, a, point);
                build_unary_op(Mul, reg(RCX, sz_64), ass, a, point);
                build_binary_op(Mov, rref8(RSP, block_size_offset, sz_64), reg(RAX, sz_64), ass, a, point);
            }
            build_unary_op(Push, reg(RBX, sz_64), ass, a, point);
            data_stack_shrink(env, (syn.array_elt.index.len - 1) * ADDRESS_SIZE);

            generate_i(syn.array_elt.array, env, ictx);

            // [RSP + 40] : Return value
            // [RSP + 32] : Block size
            // [RSP + 24] : Aligned Element size
            // [RSP + 16] : Stack Element size
            // [RSP + 8]  : Memory Offset (of element)
            // [RSP]      : Array
            // .... <index>
            // ----------------------------------------
            build_binary_op(Mov, reg(RCX, sz_64), rref8(RSP, 40, sz_64), ass, a, point);
            // Src + 
            build_binary_op(Mov, reg(RDX, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
            build_binary_op(Mov, reg(R9, sz_64), rref8(RSP, 8, sz_64), ass, a, point);
            build_binary_op(Add, reg(RDX, sz_64), reg(R9, sz_64), ass, a, point);

            // Size
            build_binary_op(Mov, reg(R8, sz_64), rref8(RSP, 16, sz_64), ass, a, point);

            generate_poly_move(reg(RCX, sz_64), reg(RDX, sz_64), reg(R8, sz_64), ass, a, point);

            // Pop unneded values from static stack
            build_binary_op(Add, reg(RSP, sz_64), imm32(40), ass, a, point);
            data_stack_shrink(env, 40);

            // Shrink variable stack
            build_binary_op(Mov, reg(R14, sz_64), rref8(RSP, 0, sz_64), ass, a, point);

        } else {
            PiType* val_type = strip_type(type);
            PiType* array_type = strip_type(get_type(syn.array_elt.array, ictx.tape));
            size_t elt_size = pi_size_of(*val_type);
            size_t offset_size = pi_size_align(elt_size, pi_align_of(*val_type));
            size_t stack_size = pi_stack_align(elt_size);

            build_binary_op(Sub, reg(RSP, sz_64), imm32(stack_size), ass, a, point);
            data_stack_grow(env, stack_size);
            int64_t dest_level = get_stack_head(env);
            for (size_t i = 0; i < syn.array_elt.index.len; i++) {
                generate_i(syn.array_elt.index.data[i], env, ictx);
            }

            size_t block_size = offset_size;
            build_binary_op(Mov, reg(RAX, sz_64), imm32(0), ass, a, point);
            for (size_t i = 0; i < syn.array_elt.index.len; i++) {
                // Calculate the source offset from the array start
                build_unary_op(Pop, reg(RDX, sz_64), ass, a, point);
                build_binary_op(Add, reg(RAX, sz_64), reg(RDX, sz_64), ass, a, point);
                build_binary_op(Mov, reg(RDX, sz_64), imm32(0), ass, a, point);
                build_binary_op(Mov, reg(RCX, sz_64), imm32(block_size), ass, a, point);
                build_unary_op(Mul, reg(RCX, sz_64), ass, a, point);

                block_size *= array_type->tile.dimensions.data[syn.array_elt.index.len - (i + 1)].val;
            }
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_shrink(env, (syn.array_elt.index.len - 1) * ADDRESS_SIZE);

            generate_i(syn.array_elt.array, env, ictx);
            int64_t current_level = get_stack_head(env);

            build_binary_op(Mov, reg(RDX, sz_64), reg(RSP, sz_64), ass, a, point);
            build_binary_op(Add, reg(RDX, sz_64), imm32(dest_level - current_level), ass, a, point);

            build_binary_op(Mov, reg(RCX, sz_64), reg(RSP, sz_64), ass, a, point);
            build_binary_op(Add, reg(RCX, sz_64), rref32(RSP, dest_level - current_level - ADDRESS_SIZE, sz_64), ass, a, point);

            generate_monomorphic_copy(RDX, RCX, elt_size, ass, a, point);
            size_t discard = dest_level - current_level;
            build_binary_op(Add, reg(RSP, sz_64), imm32(discard), ass, a, point);
            data_stack_shrink(env, discard);
        }
        break;
    }
    case SWithLoop: {
        // TODO: account for SIMD stuff (alignment, registers, etc.)
        if (is_variable_in(type, env)) {
            PiType* out_type = strip_type(type);
            PiType* elt_type = get_type(syn.with.body, ictx.tape);
            if (syn.with.fold.type == Some) {
                generate_i(syn.with.fold.element, env, ictx);
            } else {
                // Reserve space for out value
                generate_size_of(RAX, out_type, env, ass, a, point);
                build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
                build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
                data_stack_grow(env, ADDRESS_SIZE);
            }
            int64_t out_value_offset = get_stack_head(env);

            build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);
            int64_t vstack_restore_offset = get_stack_head(env);
            
            generate_size_of(RAX, elt_type, env, ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);
            int64_t stack_sz_offset = get_stack_head(env);

            generate_align_of(RDI, elt_type, env, ass, a, point);
            build_binary_op(Mov, reg(RSI, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
            generate_align_to(RSI, RDI, ass, a, point);
            build_unary_op(Push, reg(RSI, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);
            int64_t elt_sz_offset = get_stack_head(env);

            // The 'stack size' actually stores the regular size. To update this
            // so it is correct, we need to align it to the stack size
            build_binary_op(Mov, reg(RDI, sz_64), rref8(RSP, 8, sz_64), ass, a, point);
            build_binary_op(Mov, reg(RSI, sz_64), rref8(RSP, 8, sz_64), ass, a, point);
            generate_align_to(RSI, RDI, ass, a, point);
            build_binary_op(Mov, rref8(RSP, 8, sz_64), reg(RSI, sz_64), ass, a, point);

            // With Loop:
            // - start with index = [0 0 0 ...];
            // - counter < total size;
            // - vars = index // % dim
            for (size_t i = 0; i < syn.with.shape.len; i++) {
                build_unary_op(Push, imm8(0), ass, a, point);
                data_stack_grow(env, REGISTER_SIZE);
                address_bind_relative(syn.with.vars.data[i], 0, env);
            }
            // counter
            build_unary_op(Push, imm8(0), ass, a, point);
            data_stack_grow(env, REGISTER_SIZE);

            // Assign each index based on the counter
            //  Start with the smallest (innermost) index, so we loop backwards
            // 
            int64_t start_pos = get_pos(ass);
            size_t total_size = 1;
            for (size_t i = 0; i < syn.with.shape.len; i++) {
                size_t dim = syn.with.shape.data[syn.with.shape.len - (i + 1)];

                // Assign the various indices to the correct value based on the
                // counter (*RSP)
                build_binary_op(Mov, reg(RDX, sz_64), imm32(0), ass, a, point);
                build_binary_op(Mov, reg(RAX, sz_64), rrefa(RSP, 0, sz_64), ass, a, point);
                build_binary_op(Mov, reg(RDI, sz_64), imm32(total_size), ass, a, point);
                build_binary_op(Mov, reg(RSI, sz_64), imm32(dim), ass, a, point);
                // Step 1: Divide by size of subarrays 
                build_unary_op(Div, reg(RDI, sz_64), ass, a, point);
                build_binary_op(Mov, reg(RDX, sz_64), imm32(0), ass, a, point);
                // Step 2: Take modulo relative to DIM 
                build_unary_op(Div, reg(RSI, sz_64), ass, a, point);
                // Store result (DIV stores the modulo in RDX)
                build_binary_op(Mov, rrefa(RSP, (i + 1) * REGISTER_SIZE, sz_64), reg(RDX, sz_64), ass, a, point);

                // Update total size for next loop
                //   it is importatnt we to this here, so the total_size we
                //   store in RDI is JUST for arrays smaller/contained by the
                //   current one
                total_size *= dim;
            }
            size_t offset = out_value_offset - get_stack_head(env);

            // Loop itself
            generate_i(syn.with.body, env, ictx);

            if (syn.with.fold.type == Some) {
                size_t arg_offset = get_stack_head(env);
                // Call reduction function on values
                generate_i(syn.with.fold.fn, env, ictx);
                size_t fn_offset = get_stack_head(env);

                // Step 1: copy 1st arg (neutral/working element)
                build_binary_op(Sub, reg(RSP, sz_64), rrefa(RBP, stack_sz_offset, sz_64), ass, a, point);
                generate_poly_move(reg(RSP, sz_64), rrefa(RBP, out_value_offset, sz_64), rrefa(RBP, stack_sz_offset, sz_64), ass, a, point);

                // Step 2: copy 2nd arg (just generated)
                build_binary_op(Sub, reg(RSP, sz_64), rrefa(RBP, stack_sz_offset, sz_64), ass, a, point);
                generate_poly_move(reg(RSP, sz_64), rrefa(RBP, arg_offset, sz_64), rrefa(RBP, stack_sz_offset, sz_64), ass, a, point);

                // Step 3: Call
                build_binary_op(Mov, reg(RCX, sz_64), rrefa(RBP, fn_offset, sz_64), ass, a, point);
                build_unary_op(Call, reg(RCX, sz_64), ass, a, point);

                // Step 4: Move result to working element, restore VSTACK_HEAD,
                //         pop value + function
                generate_poly_move(rrefa(RBP, out_value_offset, sz_64), reg(RSP, sz_64), rrefa(RBP, stack_sz_offset, sz_64), ass, a, point);
                build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RBP, vstack_restore_offset, sz_64), ass, a, point);
                build_binary_op(Add, reg(RSP, sz_64), imm8(3 * ADDRESS_SIZE), ass, a, point);
                data_stack_shrink(env, 2 * ADDRESS_SIZE);
            } else {
                // Store value at index
                // Zero RDX (for Mul instruction)
                build_binary_op(Mov, reg(RDX, sz_64), imm32(0), ass, a, point);
                // Move index into RAX
                build_binary_op(Mov, reg(RAX, sz_64), rrefa(RSP, 0x8, sz_64), ass, a, point);
                // Move element offset into RDI (for index/storing calculations)
                build_binary_op(Mov, reg(RDI, sz_64), rrefa(RBP, elt_sz_offset, sz_64), ass, a, point);
                // Multiply index by element size (result is stored in RAX)
                build_unary_op(Mul, reg(RDI, sz_64), ass, a, point);
                // Add to the output value ptr (i.e. the array)
                build_binary_op(Add, reg(RAX, sz_64), rrefa(RBP, out_value_offset, sz_64), ass, a, point);
                generate_poly_move(reg(RAX, sz_64), reg(VSTACK_HEAD, sz_64), rrefa(RBP, elt_sz_offset, sz_64), ass, a, point);

                // Pop value, restore old VSTACK HEAD
                build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RBP, vstack_restore_offset, sz_64), ass, a, point);
                build_binary_op(Add, reg(RSP, sz_64), imm8(ADDRESS_SIZE), ass, a, point);
                data_stack_shrink(env, ADDRESS_SIZE);
            }

            // Loop end
            build_binary_op(Add, rref8(RSP, 0, sz_64), imm8(1), ass, a, point);
            build_binary_op(Cmp, rref8(RSP, 0, sz_64), imma(total_size), ass, a, point);
            AsmResult out = build_unary_op(JNE, imm32(0), ass, a, point);
            int64_t end_pos = get_pos(ass);
            set_i32_backlink(ass, out.backlink, (int32_t)(start_pos - end_pos));

            // Pop indices 
            build_binary_op(Add, reg(RSP, sz_64), imma(offset), ass, a, point);
            data_stack_shrink(env, offset);
        } else {
            PiType* out_type = strip_type(type);
            size_t stack_size = pi_stack_size_of(*out_type);
            if (syn.with.fold.type == Some) {
                generate_i(syn.with.fold.element, env, ictx);
            } else {
                // Reserve space for array (output)
                build_binary_op(Sub, reg(RSP, sz_64), imm32(stack_size), ass, a, point);
                data_stack_grow(env, stack_size);
            }

            // With Loop:
            // - start with index = [0 0 0 ...];
            // - counter < total size;
            // - vars = index // % dim

            // initialize index = [0 0 0...]
            size_t offset = 0;
            for (size_t i = 0; i < syn.with.shape.len; i++) {
                build_unary_op(Push, imm8(0), ass, a, point);
                data_stack_grow(env, REGISTER_SIZE);
                offset += REGISTER_SIZE;
                address_bind_relative(syn.with.vars.data[i], 0, env);
            }
            // counter
            build_unary_op(Push, imm8(0), ass, a, point);
            data_stack_grow(env, REGISTER_SIZE);
            offset += REGISTER_SIZE;

            // Assign each index based on the counter
            //  Start with the smallest (innermost) index, so we loop backwards
            // 
            int64_t start_pos = get_pos(ass);
            size_t total_size = 1;
            for (size_t i = 0; i < syn.with.shape.len; i++) {
                size_t dim = syn.with.shape.data[syn.with.shape.len - (i + 1)];

                // Assign the various indices to the correct value based on the
                // counter (*RSP)
                build_binary_op(Mov, reg(RDX, sz_64), imm32(0), ass, a, point);
                build_binary_op(Mov, reg(RAX, sz_64), rrefa(RSP, 0, sz_64), ass, a, point);
                build_binary_op(Mov, reg(RDI, sz_64), imm32(total_size), ass, a, point);
                build_binary_op(Mov, reg(RSI, sz_64), imm32(dim), ass, a, point);
                // Step 1: Divide by size of subarrays 
                build_unary_op(Div, reg(RDI, sz_64), ass, a, point);
                build_binary_op(Mov, reg(RDX, sz_64), imm32(0), ass, a, point);
                // Step 2: Take modulo relative to DIM 
                build_unary_op(Div, reg(RSI, sz_64), ass, a, point);
                // Store result (DIV stores the modulo in RDX)
                build_binary_op(Mov, rrefa(RSP, (i + 1) * REGISTER_SIZE, sz_64), reg(RDX, sz_64), ass, a, point);

                // Update total size for next loop
                //   it is importatnt we to this here, so the total_size we
                //   store in RDI is JUST for arrays smaller/contained by the
                //   current one
                total_size *= dim;
            }

            size_t elt_size = pi_size_of(*get_type(syn.with.body, ictx.tape));
            size_t elt_offset = pi_size_align(elt_size, pi_align_of(*get_type(syn.with.body, ictx.tape)));
            size_t elt_stack_size = pi_stack_align(elt_size);
            generate_i(syn.with.body, env, ictx);

            if (syn.with.fold.type == Some) {
                // Call reduction function on values
                build_binary_op(Sub, reg(RSP, sz_64), imm32(elt_stack_size), ass, a, point);
                generate_stack_move(0, elt_stack_size * 2 + offset, elt_stack_size, ass, a, point);
                data_stack_grow(env, elt_stack_size);
                generate_i(syn.with.fold.fn, env, ictx);
                build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
                build_unary_op(Call, reg(RCX, sz_64), ass, a, point);
                data_stack_shrink(env, elt_stack_size + ADDRESS_SIZE);

                // Move result to 
                generate_stack_move(elt_stack_size + offset, 0, elt_stack_size, ass, a, point);
                build_binary_op(Add, reg(RSP, sz_64), imm32(elt_stack_size), ass, a, point);
                data_stack_shrink(env, elt_stack_size);
            } else {
                // Store value at index
                // Zero RDX (for Mul instruction)
                build_binary_op(Mov, reg(RDX, sz_64), imm32(0), ass, a, point);
                // Move index into RAX
                build_binary_op(Mov, reg(RAX, sz_64), rrefa(RSP, elt_stack_size, sz_64), ass, a, point);
                // Move element offset into RDI (for index/storing calculations)
                build_binary_op(Mov, reg(RDI, sz_64), imm32(elt_offset), ass, a, point);
                // Multiply index by element size (result is stored in RAX)
                build_unary_op(Mul, reg(RDI, sz_64), ass, a, point);
                // Add the offset to accoult for the counder + index variables
                build_binary_op(Add, reg(RAX, sz_64), imma(offset + elt_stack_size), ass, a, point);
                // The destination is relative to RSP, so we need to add it
                build_binary_op(Add, reg(RAX, sz_64), reg(RSP, sz_64), ass, a, point);
                generate_monomorphic_copy(RAX, RSP, elt_size, ass, a, point);

                // Pop value
                build_binary_op(Add, reg(RSP, sz_64), imma(elt_stack_size), ass, a, point);
                data_stack_shrink(env, elt_stack_size);
            }

            // Loop end
            build_binary_op(Add, rref8(RSP, 0, sz_64), imm8(1), ass, a, point);
            build_binary_op(Cmp, rref8(RSP, 0, sz_64), imma(total_size), ass, a, point);
            AsmResult out = build_unary_op(JNE, imm32(0), ass, a, point);
            int64_t end_pos = get_pos(ass);
            set_i32_backlink(ass, out.backlink, (int32_t)(start_pos - end_pos));

            // Pop indices 
            build_binary_op(Add, reg(RSP, sz_64), imma(offset), ass, a, point);
            data_stack_shrink(env, offset);
        }
        break;
    }
    case SStructure: {
        PiType* struct_type = strip_type(type);
        if (is_variable_in(type, env)) {
            // Reserve space on the stack for the structure to go
            if (syn.structure.has_base == Some &&
                get_syntax(syn.structure.base, ictx.tape).type != SCheckedType) {
                generate_i(syn.structure.base, env, ictx);
            } else {
                generate_stack_size_of(RAX, type, env, ass, a, point);
                build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
                build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
                data_stack_grow(env, ADDRESS_SIZE);
            }
            int64_t head = get_stack_head(env);

            // Generate code for each of the fields (in order)
            for (size_t i = 0; i < struct_type->structure.fields.len; i++)
                generate_i(syn.structure.fields.data[i].val, env, ictx);

            // Copy the field contents into the final struct.
            // ----------------------------------------------
            // Precompute dest_pos - the position in the stack where the
            // variable pointer to the output struct is = difference between
            // here & head + offset stored on stack + field size storedon stack.
            int64_t dest_pos = 2 * ADDRESS_SIZE + (head - get_stack_head(env));
            build_unary_op(Push, imm8(0), ass, a, point);
            for (size_t i = 0; i < struct_type->structure.fields.len; i++) {
                Symbol field = struct_type->structure.fields.data[i].key;
                PiType* ty = struct_type->structure.fields.data[i].val;

                size_t source_offset = 2 * ADDRESS_SIZE;
                bool field_present = false;
                for (size_t j = syn.structure.fields.len; j > 0; j--) {
                    size_t idx = j - 1;
                    if (symbol_eq(field, syn.structure.fields.data[idx].key)) { field_present = true; break; }
                    PiType* field_ty = get_type(syn.structure.fields.data[idx].val, ictx.tape);
                    source_offset += is_variable_in(field_ty, env) ? ADDRESS_SIZE : pi_stack_size_of(*field_ty);
                }

                // Update destination with alignment
                generate_align_of(R10, ty, env, ass, a, point);
                build_binary_op(Mov, reg(R9, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
                generate_align_to(R9, R10, ass, a, point);
                build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(R9, sz_64), ass, a, point);

                generate_size_of(RAX, ty, env, ass, a, point);
                if (field_present) {
                    build_unary_op(Push, reg(RAX, sz_64), ass, a, point);

                    // Copy to dest
                    build_binary_op(Mov, reg(RSI, sz_64), rref8(RSP, dest_pos, sz_64), ass, a, point);
                    build_binary_op(Add, reg(RSI, sz_64), rref8(RSP, 8, sz_64), ass, a, point);
                    generate_poly_move(reg(RSI, sz_64), rref8(RSP, source_offset, sz_64), reg(RAX, sz_64), ass, a, point);

                    // Add to size
                    build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
                }

                // Add field size to offset
                build_binary_op(Add, rref8(RSP, 0, sz_64), reg(RAX, sz_64), ass, a, point);
            }
            // Now, copy up the stack, restore stack head
            int64_t tmps_size = head - get_stack_head(env);
            build_binary_op(Add, reg(RSP, sz_64), imma(tmps_size + ADDRESS_SIZE), ass, a, point);
            build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
            data_stack_shrink(env, tmps_size);

        } else {
            // The following code is copied exactly from the 'regular' codegen 
            // ------------
            // For structures, we have to be careful - this is because the order in
            // which arguments are evaluated is not necessarily the order in which
            // arguments are inserted into the structure.

            // Step 1: Make room on the stack for our struct (OR, just generate the
            // base struct)
            if (syn.structure.has_base == Some &&
                get_syntax(syn.structure.base, ictx.tape).type != SCheckedType) {
                generate_i(syn.structure.base, env, ictx);
            } else {
                size_t struct_size = pi_stack_size_of(*struct_type);
                build_binary_op(Sub, reg(RSP, sz_64), imm32(struct_size), ass, a, point);
                data_stack_grow(env, struct_size);
            }

            // Step 2: evaluate each element/variable binding
            for (size_t i = 0; i < syn.structure.fields.len; i++) {
                generate_i(syn.structure.fields.data[i].val, env, ictx);
            }
        
            // Step 3: copy each element of the array into it's place on the stack.
            // Note: for, e.g. Struct [.x I64] [.y I64] we expect the stack to look 
            // something like the below.
            // ...  ..
            // 144 y  } Destination - elements are ordered bottom-top
            // 136 x  } 
            // --- 
            // 128 x   } Source - elements can be in any arbitrary order 
            // 120 y   } <`top' of stack - grows down>
            // ------------

            // Copy from the bottom (of the destination) to the top (also of the destination) 
            size_t source_region_size = 0;
            for (size_t i = 0; i < syn.structure.fields.len; i++) {
                source_region_size += pi_stack_size_of(*get_type(syn.structure.fields.data[i].val, ictx.tape)); 
            }
            size_t src_offset = 0;
            for (size_t i = 0; i < syn.structure.fields.len; i++) {
                // Find the field in the source & compute offset
                size_t dest_offset = 0;
                for (size_t j = 0; j < struct_type->structure.fields.len; j++) {
                    PiType* t = struct_type->structure.fields.data[j].val;
                    dest_offset = pi_size_align(dest_offset, pi_align_of(*t)); 

                    if (symbol_eq(syn.structure.fields.data[i].key, struct_type->structure.fields.data[j].key)) {
                        break; // offset is correct, end the loop
                    }
                    dest_offset += pi_size_of(*t); 
                }

                // We now both the source_offset and dest_offset. These are both
                // relative to the 'bottom' of their respective structures.
                // Therefore, we now need to find their offsets relative to the `top'
                // of the stack.
                size_t field_size = pi_size_of(*get_type(syn.structure.fields.data[i].val, ictx.tape));
                src_offset += pi_stack_align(field_size);
                size_t src_stack_offset = source_region_size - src_offset;
                size_t dest_stack_offset = source_region_size + dest_offset;

                // Now, move the data.
                generate_stack_move(dest_stack_offset, src_stack_offset, field_size, ass, a, point);
            }

            // Remove the space occupied by the temporary values 
            build_binary_op(Add, reg(RSP, sz_64), imm32(source_region_size), ass, a, point);
            data_stack_shrink(env, source_region_size);
            break;
        }
        break;
    }
    case SProjector: {
        PiType* source_type = strip_type(get_type(syn.projector.val, ictx.tape));
        if (source_type->sort == TStruct) {
            // -----------------------------------------------------------------
            //
            //                               STRUCTURE
            //
            // -----------------------------------------------------------------

            if (is_variable_in(source_type, env)) {
                bool is_variable = is_variable_in(type, env);
                size_t out_sz = is_variable
                    ? ADDRESS_SIZE
                    : pi_stack_size_of(*type);
                if (is_variable) {
                    generate_stack_size_of(RAX, type, env, ass, a, point);
                    build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
                    build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
                    data_stack_grow(env, ADDRESS_SIZE);
                } else {
                    build_binary_op(Sub, reg(RSP, sz_64), imma(out_sz), ass, a, point);
                    build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
                    data_stack_grow(env, out_sz + ADDRESS_SIZE);
                }

                generate_i(syn.projector.val, env, ictx);
                generate_offset_of(RAX, syn.projector.field, source_type->structure.fields, env, ass, a, point);
                build_binary_op(Add, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);

                if (is_variable) {
                    generate_size_of(RAX, type, env, ass, a, point);
                    build_binary_op(Mov, reg(R10, sz_64), rref8(RSP, 0x8, sz_64), ass, a, point);
                    generate_poly_move(reg(R10, sz_64), reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);

                    build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RSP, 0x8, sz_64), ass, a, point);
                    build_binary_op(Add, reg(RSP, sz_64), imm8(0x8), ass, a, point);
                    data_stack_shrink(env, ADDRESS_SIZE);
                } else {
                    // TODO: replace with LEA
                    build_binary_op(Mov, reg(R10, sz_64), reg(RSP, sz_64), ass, a, point);
                    build_binary_op(Add, reg(R10, sz_64), imm8(0x10), ass, a, point);
                    generate_monomorphic_copy(R10, VSTACK_HEAD, out_sz, ass, a, point);
                    build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RSP, 0x8, sz_64), ass, a, point);
                    build_binary_op(Add, reg(RSP, sz_64), imm8(0x10), ass, a, point);
                    data_stack_shrink(env, 2 * ADDRESS_SIZE);
                }
            } else {
                size_t out_sz = pi_stack_size_of(*type);
                build_binary_op(Sub, reg(RSP, sz_64), imm32(out_sz), ass, a, point);
                data_stack_grow(env, out_sz);

                // Second, generate the structure/instance object
                generate_i(syn.projector.val, env, ictx);
                size_t src_sz = pi_stack_size_of(*source_type);
                // Now, copy the structure to the destination
                // for this, we need the struct size + offset of field in the struct
                size_t offset = 0;
                for (size_t i = 0; i < source_type->structure.fields.len; i++) {
                    size_t align = pi_align_of(*(PiType*)source_type->structure.fields.data[i].val);
                    offset = pi_size_align(offset, align);
                    if (symbol_eq(source_type->structure.fields.data[i].key, syn.projector.field))
                        break;
                    offset += pi_size_of(*(PiType*)source_type->structure.fields.data[i].val);
                }

                generate_stack_move(src_sz, offset, out_sz, ass, a, point);
                // Now, remove the original struct from the stack
                build_binary_op(Add, reg(RSP, sz_64), imm32(src_sz), ass, a, point);

                data_stack_shrink(env, src_sz);
            } 
        } else {
            // -----------------------------------------------------------------
            //
            //                              INSTANCE
            //
            // -----------------------------------------------------------------

            // Generate the instance object
            generate_i(syn.projector.val, env, ictx);
            // Instances are passed by reference, and so occupy an address size
            size_t src_sz = ADDRESS_SIZE;

            bool field_is_var = is_variable_in(type, env);
            bool offset_is_var = false;
            bool is_implicit = false;
            for (size_t i = 0; i < source_type->instance.implicit_fields.len; i++) {
                offset_is_var |= is_variable_in(source_type->instance.implicit_fields.data[i].val, env);

                // Note: we only break *after* checking the field, as the offset
                //       of a field is dependent on its' alignment
                if (symbol_eq(source_type->instance.implicit_fields.data[i].key, syn.projector.field)) {
                    is_implicit = true;
                    break;
                }
            }
            if (!is_implicit) {
                for (size_t i = 0; i < source_type->instance.fields.len; i++) {
                    offset_is_var |= is_variable_in(source_type->instance.fields.data[i].val, env);

                    // Note: we only break *after* checking the field, as the offset
                    //       of a field is dependent on its' alignment
                    if (symbol_eq(source_type->instance.fields.data[i].key, syn.projector.field))
                        break;
                }
            }

            if (!field_is_var && !offset_is_var) {
                // Pop the pointer to the instance from the stack - store in RSI
                data_stack_shrink(env, src_sz);
                build_unary_op(Pop, reg(RSI, sz_64), ass, a, point);

                // Now, calculate offset for field 
                size_t offset = 0;
                for (size_t i = 0; i < source_type->instance.implicit_fields.len; i++) {
                    offset = pi_size_align(offset, pi_align_of(*(PiType*)source_type->instance.implicit_fields.data[i].val));
                    if (symbol_eq(source_type->instance.implicit_fields.data[i].key, syn.projector.field))
                        break;
                    offset += pi_size_of(*(PiType*)source_type->instance.implicit_fields.data[i].val);
                }
                if (!is_implicit) {
                    for (size_t i = 0; i < source_type->instance.fields.len; i++) {
                        offset = pi_size_align(offset, pi_align_of(*(PiType*)source_type->instance.fields.data[i].val));
                        if (symbol_eq(source_type->instance.fields.data[i].key, syn.projector.field))
                            break;
                        offset += pi_size_of(*(PiType*)source_type->instance.fields.data[i].val);
                    }
                }
                build_binary_op(Add, reg(RSI, sz_64), imm32(offset), ass, a, point);

                size_t val_sz = pi_size_of(*type);
                size_t val_stack_sz = pi_stack_align(val_sz);
                build_binary_op(Sub, reg(RSP, sz_64), imm32(val_stack_sz), ass, a, point);
                data_stack_grow(env, val_stack_sz);

                generate_monomorphic_copy(RSP, RSI, val_sz, ass, a, point);
            } else if (!field_is_var && offset_is_var) {
                // Now, calculate offset for field 
                generate_trait_offset_of(RDI, syn.projector.field, source_type->instance.implicit_fields, source_type->instance.fields, env, ass, a, point);

                // Pop the pointer to the instance from the stack - store in RSI
                data_stack_shrink(env, src_sz);
                build_unary_op(Pop, reg(RSI, sz_64), ass, a, point);
                build_binary_op(Add, reg(RSI, sz_64), reg(RDI, sz_64), ass, a, point);

                size_t val_sz = pi_size_of(*type);
                size_t val_stack_sz = pi_stack_align(val_sz);
                build_binary_op(Sub, reg(RSP, sz_64), imm32(val_stack_sz), ass, a, point);
                data_stack_grow(env, val_stack_sz);

                generate_monomorphic_copy(RSP, RSI, val_sz, ass, a, point);
            } else {
                // Note: stack remains unchanged; as we popped of instance, but
                //       dynamic stack val ptr

                // Generate field offset and size. 
                generate_trait_offset_of(RDI, syn.projector.field, source_type->instance.implicit_fields, source_type->instance.fields, env, ass, a, point);
                build_unary_op(Push, reg(RDI, sz_64), ass, a, point);
                generate_size_of(RAX, type, env, ass, a, point);
                build_unary_op(Push, reg(RAX, sz_64), ass, a, point);

                build_binary_op(Mov, reg(R9, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
                build_binary_op(Mov, reg(R8, sz_64), imm32(STACK_ALIGN), ass, a, point);
                generate_align_to(R9, R8, ass, a, point);

                build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
                build_unary_op(Pop, reg(RDI, sz_64), ass, a, point);

                // source
                build_unary_op(Pop, reg(RSI, sz_64), ass, a, point);
                build_binary_op(Add, reg(RSI, sz_64), reg(RDI, sz_64), ass, a, point);

                build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);

                build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
                generate_poly_move(reg(VSTACK_HEAD, sz_64), reg(RSI, sz_64), reg(RAX, sz_64), ass, a, point);
            }
        }
        break;
    }
    case SInstance: {
      /**
       * From the perspective of a user, all instances are values where
       * (size-of i) == (size-of Address) for any instance i. From the
       * perspective of code-generation, however, there are two kinds of
       * instances:
       *
       * Non-parametric instances
       * ------------------------
       *  These are the simpler variety: code-generation proceeds similarly to
       *  structures, except first some temporary space is allocated and then
       *  the instance is stored in that. If a module defines this instance, it
       *  simbly copies the memory into its own.
       *
       * Parametric instances
       * --------------------
       *  These are functions which take in a set of types and implicits,
       *  returning a new instance. Parametric instance functions are then
       *  instantiated by the type-checker at compile-time.
       *
       *  In order to preserve the calling convention of instances, a lookup
       *  buffer/table is used, with the addresses of the relevant 'proc's in
       *  the code for the instance. Before an instance function is called,
       *  these addresses are replaced with wrappers which transparently pass
       *  through their arguments while instantiating the type/instance
       *  arguments for the instance, i.e. they form a sort of closure.
       *
       *  Note/TODO: usage of local functions in this context won't work well?
       *   How to fix local functinos...
       *   - Make them local state and therad through
       *   -
       * OR Just monomorphize...
       * 
       * TODO: Recently added higher kinds to the typechecker, for now, codegen
       * needs to check that any instances only supply kinds whose size does NOT
       * depend on their parameters.
       * 
       */

        if (syn.instance.params.len > 0) {
            // TODO: in this instance, we really *actually* want to defer the
            // generation of the instance code as we do with functions.
            // (parametric instances are effectively functions).
            void* instance_address = get_instructions(target.code_aux).data;
            instance_address += get_instructions(target.code_aux).len;

            // Generate procedure value (push the address onto the stack)
            AsmResult out = build_binary_op(Mov, reg(RAX, sz_64), imm64((uint64_t)instance_address), ass, a, point);
            backlink_code(target, out.backlink, links);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);

            // Now, change the target and the assembler, such that code is now
            // generated in the 'code segment'. Then, generate the function body
            ass = target.code_aux;
            target.target = target.code_aux;
            ictx.target = target;

            generate_polymorphic_instance(syn.instance.params, ref, env, ictx);
        } else {
            // TODO: account for if instances / implicits.len > 0

            size_t immediate_sz = 0;
            for (size_t i = 0; i < type->instance.implicit_fields.len; i++) {
                immediate_sz = pi_size_align(immediate_sz, pi_align_of(*(PiType*)type->instance.implicit_fields.data[i].val));
                immediate_sz += pi_size_of(*(PiType*)type->instance.implicit_fields.data[i].val);
            }
            for (size_t i = 0; i < type->instance.fields.len; i++) {
                immediate_sz = pi_size_align(immediate_sz, pi_align_of(*(PiType*)type->instance.fields.data[i].val));
                immediate_sz += pi_size_of(*(PiType*)type->instance.fields.data[i].val);
            }
            build_binary_op(Mov, reg(RSI, sz_64), imm32(immediate_sz), ass, a, point);
            generate_tmp_malloc(reg(RAX, sz_64), reg(RSI, sz_64), ass, a, point);

            // Grow by address size to account for the fact that the for loop
            // keeps an address for the current field, which is updated each iteration.
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);

            // To generate account for the fact that instance fields *may be*  out of order, 
            // we first generate all fields (arbitrary order), THEN move the
            // fields into the allocated memory
            int64_t stack_head = get_stack_head(env);
            for (size_t i = 0; i < syn.instance.implicit_fields.len; i++) {
                SynRef val = syn.instance.implicit_fields.data[i].val;
                generate_i(val, env, ictx);
            }
            int64_t implicit_stack_head = get_stack_head(env);
            for (size_t i = 0; i < syn.instance.fields.len; i++) {
                SynRef val = syn.instance.fields.data[i].val;
                generate_i(val, env, ictx);
            }
            size_t total_src_size = stack_head - get_stack_head(env);
            size_t implicit_source = implicit_stack_head - get_stack_head(env);

            // Alignment
            size_t index_offset = 0;
            for (size_t i = 0; i < type->instance.implicit_fields.len; i++) {
                Symbol field = type->instance.implicit_fields.data[i].key;
                PiType* ty = type->instance.implicit_fields.data[i].val;

                size_t source_offset = implicit_source;
                for (size_t j = syn.instance.implicit_fields.len; j > 0; j--) {
                    size_t idx = j - 1;
                    if (symbol_eq(field, syn.instance.implicit_fields.data[idx].key)) { break; }
                    PiType* field_ty = get_type(syn.instance.implicit_fields.data[idx].val, ictx.tape);
                    source_offset += is_variable_in(field_ty, env) ? ADDRESS_SIZE : pi_stack_size_of(*field_ty);
                }
                size_t val_size = pi_size_of(*ty);
                size_t val_align = pi_align_of(*ty);


                // Retrieve index (ptr) and align it
                // TODO (BUG): Check offset is < int8_t max.
                build_binary_op(Mov, reg(RCX, sz_64), rref8(RSP, total_src_size, sz_64), ass, a, point);
                size_t aligned_offset = pi_size_align(index_offset, val_align);
                build_binary_op(Add, reg(RCX, sz_64), imm32(aligned_offset), ass, a, point);

                // Retrieve Dest ptr
                build_binary_op(Mov, reg(RDX, sz_64), reg(RSP, sz_64), ass, a, point);
                build_binary_op(Add, reg(RDX, sz_64), imm32(source_offset), ass, a, point);

                // TODO (check if should replace with stack copy/move)
                generate_monomorphic_copy(RCX, RDX, val_size, ass, a, point);

                // We need to increment the current field index to be able to access
                // the next
                index_offset += val_size;
            }
            for (size_t i = 0; i < type->instance.fields.len; i++) {
                Symbol field = type->instance.fields.data[i].key;
                PiType* ty = type->instance.fields.data[i].val;

                size_t source_offset = 0;
                for (size_t j = syn.instance.fields.len; j > 0; j--) {
                    size_t idx = j - 1;
                    if (symbol_eq(field, syn.instance.fields.data[idx].key)) { break; }
                    PiType* field_ty = get_type(syn.instance.fields.data[idx].val, ictx.tape);
                    source_offset += is_variable_in(field_ty, env) ? ADDRESS_SIZE : pi_stack_size_of(*field_ty);
                }
                size_t val_size = pi_size_of(*ty);
                size_t val_align = pi_align_of(*ty);


                // Retrieve index (ptr) and align it
                // TODO (BUG): Check offset is < int8_t max.
                build_binary_op(Mov, reg(RCX, sz_64), rref8(RSP, total_src_size, sz_64), ass, a, point);
                size_t aligned_offset = pi_size_align(index_offset, val_align);
                build_binary_op(Add, reg(RCX, sz_64), imm32(aligned_offset), ass, a, point);

                // Retrieve Dest ptr
                build_binary_op(Mov, reg(RDX, sz_64), reg(RSP, sz_64), ass, a, point);
                build_binary_op(Add, reg(RDX, sz_64), imm32(source_offset), ass, a, point);

                // TODO (check if should replace with stack copy/move)
                generate_monomorphic_copy(RCX, RDX, val_size, ass, a, point);

                // We need to increment the current field index to be able to access
                // the next
                index_offset += val_size;
            }
            // Pop all values from stack
            // Note: we don't shrink as the final address (on stack) is accounted
            // for by the 'grow' prior to the above for-loop
            build_binary_op(Add, reg(RSP, sz_64), imm32(total_src_size), ass, a, point);
            data_stack_shrink(env, total_src_size);
        }
        break;
    }
    case SConstructor: {
        PiType* src_type = strip_type(type); 
        if (src_type->sort == TEnum) {
            if (is_variable_in(type, env)) {
                PiType* enum_type = src_type;
                generate_size_of(RAX, enum_type, env, ass, a, point);
                LocationSize sz = tag_size_sz(enum_type->enumeration.tag_size);
                build_binary_op(Sub, reg(R14, sz_64), reg(RAX, sz_64), ass, a, point);
                build_binary_op(Mov, rref8(R14, 0, sz), imm32(syn.constructor.tag), ass, a, point);
                build_unary_op(Push, reg(R14, sz_64), ass, a, point);
                data_stack_grow(env, ADDRESS_SIZE);
            } else {
                PiType* enum_type = src_type;
                size_t enum_size = pi_stack_size_of(*enum_type);
                LocationSize sz = tag_size_sz(enum_type->enumeration.tag_size);
                build_binary_op(Sub, reg(RSP, sz_64), imma(enum_size), ass, a, point);
                build_binary_op(Mov, rref8(RSP, 0, sz), imma(syn.constructor.tag), ass, a, point);
                data_stack_grow(env, enum_size);
            }
        } else {
            // Max size of flag is 64 bit, so push on stack = push 64-bit number
            build_binary_op(Mov, reg(RCX, sz_64), imm64(1 << syn.variant.tag), ass, a, point);
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
            data_stack_grow(env, 8);
        }
        break;
    }
    case SVariant: {
        if (is_variable_in(type, env)) {
            generate_stack_size_of(RAX, type, env, ass, a, point);
            build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
            build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);
            int64_t head = get_stack_head(env);

            // Set the tag
            PiType* enum_type = strip_type(type);
            LocationSize sz = tag_size_sz(enum_type->enumeration.tag_size);
            build_binary_op(Mov, rref8(VSTACK_HEAD, 0, sz), imm32(syn.constructor.tag), ass, a, point);

            // Generate each argument
            for (size_t i = 0; i < syn.variant.args.len; i++) {
                generate_i(syn.variant.args.data[i], env, ictx);
            }

            // Now, copy arguments up into the variant.
            // ----------------------------------------

            // push the dest offset (starts ad address size) 
            build_unary_op(Push, imm8(ADDRESS_SIZE), ass, a, point);
            int64_t dest_pos = (head - get_stack_head(env));

            size_t source_offset = 0;
            for (size_t i = 0; i < syn.variant.args.len; i++) {
                PiType* field_ty = get_type(syn.variant.args.data[i], ictx.tape);
                // We now have both the source_offset and dest_offset. These are both
                // relative to the 'bottom' of their respective structures.
                // Therefore, we now need to find their offsets relative to the `top'
                // of the stack.
                if (is_variable_in(field_ty, env)) {
                    // Update destination with alignment
                    generate_align_of(R10, field_ty, env, ass, a, point);
                    build_binary_op(Mov, reg(R9, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
                    generate_align_to(R9, R10, ass, a, point);
                    build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(R9, sz_64), ass, a, point);

                    generate_size_of(RAX, field_ty, env, ass, a, point);
                    build_unary_op(Push, reg(RAX, sz_64), ass, a, point);

                    // Copy to dest
                    build_binary_op(Mov, reg(RDI, sz_64), rref8(RSP, dest_pos + (2*ADDRESS_SIZE), sz_64), ass, a, point);
                    build_binary_op(Add, reg(RDI, sz_64), rref8(RSP, 8, sz_64), ass, a, point);
                    generate_poly_move(reg(RDI, sz_64), rref8(RSP, source_offset + 2*ADDRESS_SIZE, sz_64), reg(RAX, sz_64), ass, a, point);

                    // Add field size to dest offset
                    build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
                    build_binary_op(Add, rref8(RSP, 0, sz_64), reg(RAX, sz_64), ass, a, point);

                    source_offset += ADDRESS_SIZE;
                } else {
                    size_t field_size = pi_size_of(*field_ty);
                    build_binary_op(Mov, reg(R9, sz_64), imm32(pi_align_of(*field_ty)), ass, a, point);
                    build_binary_op(Mov, reg(R9, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
                    generate_align_to(R9, R10, ass, a, point);
                    build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(R9, sz_64), ass, a, point);

                    build_binary_op(Mov, reg(RDI, sz_64), rref8(RSP, dest_pos + ADDRESS_SIZE, sz_64), ass,a, point);
                    build_binary_op(Add, reg(RDI, sz_64), rref8(RSP, 0, sz_64), ass,a, point);

                    build_binary_op(Mov, reg(RSI, sz_64), reg(RSP, sz_64), ass,a, point);
                    generate_monomorphic_copy(RDI, RSI, field_size, ass, a, point);

                    build_binary_op(Add, rref8(RSP, 0, sz_64), imm32(field_size), ass, a, point);
                    source_offset += pi_stack_align(field_size);
                }
            }
            data_stack_shrink(env, dest_pos);
            build_binary_op(Add, reg(RSP, sz_64), imm32(dest_pos + ADDRESS_SIZE), ass, a, point);
            build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RSP, 0, sz_64), ass, a, point);

        } else {
            PiType* src_type = strip_type(type);
            if (src_type->sort == TEnum) {
                PiType* enum_type = src_type;
                size_t enum_stack_size = pi_stack_size_of(*enum_type);
                size_t variant_stack_size = calc_variant_stack_size(enum_type->enumeration.variants.data[syn.variant.tag].val);

                // Make space to fit the (final) variant
                build_binary_op(Sub, reg(RSP, sz_64), imm32(enum_stack_size), ass, a, point);
                data_stack_grow(env, enum_stack_size);

                // Set the tag
                size_t tag_size = enum_type->enumeration.tag_size / 8;
                LocationSize sz = tag_size_sz(enum_type->enumeration.tag_size);
                build_binary_op(Mov, rref8(RSP, 0, sz), imma(syn.constructor.tag), ass, a, point);

                // Generate each argument
                for (size_t i = 0; i < syn.variant.args.len; i++) {
                    generate_i(syn.variant.args.data[i], env, ictx);
                }

                PtrArray args = *(PtrArray*)enum_type->enumeration.variants.data[syn.variant.tag].val;

                // Note: items are placed on the stack in reverse order, i.e. the
                //  'first' element in the enum is highest up in the stack. We will
                //  copy in the same order as they were generated, i.e. 'highest'
                //  goes first, meanig that the first source is (variant_stack_size - tag) - stack_size_of(first_elt)
                //  as the 'subtraction' happens in the loop, we just initialize to
                //  variant_stack_size (same as dest)
                size_t src_stack_offset = variant_stack_size;
                size_t dest_stack_offset = variant_stack_size + tag_size;
                for (size_t i = 0; i < syn.variant.args.len; i++) {
                    size_t field_size = pi_size_of(*(PiType*)args.data[i]);
                    size_t field_align = pi_align_of(*(PiType*)args.data[i]);
                    if (field_size == 0) continue;

                    dest_stack_offset = pi_size_align(dest_stack_offset, field_align);
                    src_stack_offset -= pi_stack_align(field_size);
                    generate_stack_move(dest_stack_offset, src_stack_offset, field_size, ass, a, point);
                    dest_stack_offset += field_size;
                }

                // Remove the space occupied by the temporary values, then update
                // bookkeeping accordingly 
                build_binary_op(Add, reg(RSP, sz_64), imm32(variant_stack_size), ass, a, point);
                data_stack_shrink(env, variant_stack_size);
            } else {
                // Max size of flag is 64 bit, so push on stack = push 64-bit number
                build_binary_op(Mov, reg(RCX, sz_64), imm64(1 << syn.variant.tag), ass, a, point);
                build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
                data_stack_grow(env, 8);
            }
        }
        break;
    }
    case SFlags: {
        if (syn.flags.flags.len == 0) {
            build_unary_op(Push, imm8(0), ass, a, point);
            data_stack_grow(env, REGISTER_SIZE);
        }
        for (size_t i = 0; i < syn.flags.flags.len; i++) {
            generate_i(syn.flags.flags.data[i], env, ictx);
        }
        for (size_t i = 1; i < syn.flags.flags.len; i++) {
            build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
            build_binary_op(Or, rref8(RSP, 0, sz_64), reg(RCX, sz_64), ass, a, point);
            data_stack_shrink(env, REGISTER_SIZE);
        }
        break;
    }
    case SFlagsIntersect: {
        PiType* flags_type = strip_type(get_type(ref, ictx.tape));
        if (syn.flags.flags.len == 0) {
            build_binary_op(Mov, reg(RCX, sz_64), imm64(UINT64_MAX >> (64 - flags_type->flags.flag_values.len)), ass, a, point);
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
            data_stack_grow(env, REGISTER_SIZE);
        }
        for (size_t i = 0; i < syn.flags_intersect.flags.len; i++) {
            generate_i(syn.flags_intersect.flags.data[i], env, ictx);
        }
        for (size_t i = 1; i < syn.flags_intersect.flags.len; i++) {
            build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
            build_binary_op(And, rref8(RSP, 0, sz_64), reg(RCX, sz_64), ass, a, point);
            data_stack_shrink(env, REGISTER_SIZE);
        }
        break;
    }
    case SFlagsEmpty: {
        generate_i(syn.flags_empty.val, env, ictx);
        build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RDX, sz_64), imm32(0), ass, a, point);
        build_binary_op(Cmp, reg(RAX, sz_64), reg(RDX, sz_64), ass, a, point);
        build_unary_op(SetE, reg(RCX, sz_64), ass, a, point);
        build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
        break;
    }
    case SMatch: {
        // Generate code for the value
        SynRef match_value = syn.match.val;
        PiType* enum_type = strip_type(get_type(syn.match.val, ictx.tape));

        if (is_variable_in(enum_type, env)) {
            build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);
            int64_t var_head_offset = get_stack_head(env);
            generate_i(match_value, env, ictx);

            SizeArray back_positions = mk_size_array(syn.match.clauses.len, a);
            SizeArray back_refs = mk_size_array(syn.match.clauses.len, a);

            // For each pattern match, generate two things 
            // 1. A comparison/check that the pattern has been matched
            // 2. A jump to the relevant location
            for (size_t i = 0; i < syn.match.clauses.len; i++) {
                SynClause clause = *(SynClause*)syn.match.clauses.data[i];

                // Note: the match value is on the variable stack, so we use VSTACK_HEAD.
                AsmResult out;
                if (!clause.is_wildcard)  {
                    LocationSize sz = tag_size_sz(enum_type->enumeration.tag_size);
                    build_binary_op(Cmp, rref8(VSTACK_HEAD, 0, sz), imma(clause.tag), ass, a, point);
                    out = build_unary_op(JE, imm32(0), ass, a, point);
                } else {
                    out = build_unary_op(JMP, imm32(0), ass, a, point);
                }
                push_size(get_pos(ass), &back_positions);
                push_size(out.backlink, &back_refs);
            }

            // The 'body positions' and 'body_refs' store the inidices we need to
            // use to calculate jumps (and the bytes we need to update with those jumps)
            SizeArray body_positions = mk_size_array(syn.match.clauses.len, a);
            U64Array body_refs = mk_u64_array(syn.match.clauses.len, a);

            for (size_t i = 0; i < syn.match.clauses.len; i++) {
                // 1. Backpatch the jump to this clause that it jumps to here
                size_t branch_pos = back_positions.data[i];
                size_t branch_ref = back_refs.data[i];

                // calc backlink offset
                size_t body_pos = get_pos(ass);
                if (body_pos - branch_pos > INT32_MAX) {
                    throw_error(point, mv_cstr_doc("Jump in match too large", a));
                } 

                set_i32_backlink(ass, branch_ref, (int32_t)(body_pos - branch_pos));

                SynClause clause = *(SynClause*)syn.match.clauses.data[i];
                PtrArray variant_types = {};

                // Wilcards don't bind, and their 'tag' should be ignored
                if (!clause.is_wildcard) {
                    variant_types = *(PtrArray*)enum_type->enumeration.variants.data[clause.tag].val;
                }

                // Bind Clause Vars 
                // ------------------
                // At this point, it is known that the value within the enum is
                // on the variable stack, so we need to unpack the member(s)
                // individually before binding them.
                //
                // At this point, the stacks look like:
                //  Static Stack   │  Variable Stack
                // ────────────────┼──────────────────
                //      ...        │     ...
                //      ...        │     val2
                //   <val ptr> ────│─┐   val1
                //                 │ └─→ tag
                //                 │
                //                 │
                //                 │
                // What we do is progressively update <val ptr> to point to
                // val1, val2, ..., writing those values out to the static
                // stack. If val1 is a variable value, then we just push the
                // current value of <val ptr> on the static stack, otherwise if
                // it is static then we fully copy it out.
                int64_t current_val_ptr_offset = get_stack_head(env);

                // The first step is adding the tag size to <val ptr> so that it
                // points to val 1. We don't worry about alignment here, because
                // aligning the <val ptr> to the current value is done in the
                // loop as the first thing each iteration.
                size_t tag_size = enum_type->enumeration.tag_size / 8;
                build_binary_op(Add, rref8(RSP, 0, sz_64), imm8(tag_size), ass, a, point);

                BindingArray vars = mk_binding_array(variant_types.len, a);
                size_t binding_size = 0;
                for (size_t i = 0; i < variant_types.len; i++) {
                    PiType* ty = variant_types.data[i];

                    if (is_variable_in(ty, env)) {
                        Binding bind = (Binding) {
                            .sym = clause.vars.data[i],
                            .size = ADDRESS_SIZE,
                            .align = ADDRESS_SIZE,
                            .is_variable = true,
                        };
                        push_binding(bind, &vars);

                        // TODO (BUG): account for alignment
                        build_binary_op(Sub, reg(RSP, sz_64), imm8(ADDRESS_SIZE), ass, a, point);
                        build_binary_op(Mov, reg(RCX, sz_64), rref8(RBP, current_val_ptr_offset, sz_64), ass, a, point);
                        build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(RCX, sz_64), ass, a, point);
                        data_stack_grow(env, ADDRESS_SIZE);
                        binding_size += ADDRESS_SIZE;

                        if (i + 1 != variant_types.len) {
                            generate_size_of(RAX, ty, env, ass, a, point);
                            build_binary_op(Add, rref8(RBP, current_val_ptr_offset, sz_64), reg(RAX, sz_64), ass, a, point);
                        }

                    } else {
                        size_t arg_sz = pi_stack_size_of(*ty);
                        Binding bind = (Binding) {
                            .sym = clause.vars.data[i],
                            .size = arg_sz,
                            .align = ADDRESS_SIZE, // TODO: is this correct?
                            .is_variable = false,
                        };
                        push_binding(bind, &vars);

                        build_binary_op(Sub, reg(RSP, sz_64), imma(arg_sz), ass, a, point);
                        data_stack_grow(env, arg_sz);
                        binding_size += arg_sz;

                        // Push the value onto the stack - perform a monomorphic stack copy
                        // TODO (bug) there is no copy here? polymorphic match may bind
                        // garbage data?
                    }
                }
                address_bind_enum_vars(vars, tag_size, true, env);

                generate_i(clause.body, env, ictx);
                if (is_variable_in(type, env)) {
                    data_stack_shrink(env, ADDRESS_SIZE);
                } else {
                    data_stack_shrink(env, pi_stack_size_of(*get_type(clause.body, ictx.tape)));
                }

                // Generate jump to end of match expression to be backlinked later
                AsmResult out = build_unary_op(JMP, imm32(0), ass, a, point);
                push_size(get_pos(ass), &body_positions);
                push_u64(out.backlink, &body_refs);

                address_unbind_enum_vars(env);
                build_binary_op(Add, reg(RSP, sz_64), imma(binding_size), ass, a, point);
                data_stack_grow(env, binding_size);
            }

            // Finally, backlink all jumps from the bodies to the end.
            size_t curr_pos = get_pos(ass);
            for (size_t i = 0; i < body_positions.len; i++) {
                size_t body_pos = body_positions.data[i];
                size_t body_ref = body_refs.data[i];

                if (curr_pos - body_pos > INT32_MAX) {
                    throw_error(point, mv_cstr_doc("Jump in match too large", a));
                } 

                set_i32_backlink(ass, body_ref, (int32_t)(curr_pos - body_pos));
            }

            // Cleanup code: All branches of the enum will jump here. 
            //  This lets us copy the resultant value up the stack.
            int64_t current_head_offset = get_stack_head(env);
            if (is_variable_in(type, env)) {
                size_t mov_offset = var_head_offset - current_head_offset;
                generate_size_of(RAX, type, env, ass, a, point);

                // Allocate space on the variable stack, then copy the variable value up the variable stack
                build_binary_op(Mov, reg(R10, sz_64), reg(VSTACK_HEAD, sz_64), ass, a, point);

                build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RBP, var_head_offset, sz_64), ass, a, point);
                build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
                generate_poly_move(reg(R10, sz_64), reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);

                // Restore the data stack.
                build_binary_op(Add, reg(RSP, sz_64), imma(mov_offset), ass, a, point);
                build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(VSTACK_HEAD, sz_64), ass, a, point);
                data_stack_shrink(env, mov_offset);
            } else {
                // Restore old variable stack head (pop variable stack values)
                build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RBP, var_head_offset, sz_64), ass, a, point);

                // Move the value up the stack 
                size_t val_sz = pi_stack_size_of(*type);
                size_t mov_offset = (var_head_offset + ADDRESS_SIZE) - current_head_offset - val_sz;
                generate_stack_move(mov_offset, 0, val_sz, ass, a, point);

                // Pop intermediate data stack contents
                build_binary_op(Add, reg(RSP, sz_64), imm32(mov_offset), ass, a, point);
                data_stack_shrink(env, mov_offset);
            }

        } else {
            // Generate code for the value
            size_t enum_stack_size = pi_stack_size_of(*get_type(match_value, ictx.tape));
            size_t out_size = pi_stack_size_of(*type);

            generate_i(match_value, env, ictx);

            SizeArray back_positions = mk_size_array(syn.match.clauses.len, a);
            SizeArray back_refs = mk_size_array(syn.match.clauses.len, a);

            // For each pattern match, generate two things 
            // 1. A comparison/check that the pattern has been matched
            // 2. A jump to the relevant location
            for (size_t i = 0; i < syn.match.clauses.len; i++) {
                SynClause clause = *(SynClause*)syn.match.clauses.data[i];
                AsmResult out;
                if (!clause.is_wildcard) {
                    LocationSize sz = tag_size_sz(enum_type->enumeration.tag_size);
                    // TODO: this was done because CMP with rref8/imm32 doesn't
                    //   work well for memory operands with size < 64 - there is
                    //   commented out test in assembler_binary_op_tests that is
                    //   currently failing otherwise.
                    // For now, move/zero-extend before comparing to the tag
                    build_binary_op(Mov, reg(RCX, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
                    switch (sz) {
                    case sz_8:
                    case sz_16:
                      build_binary_op(MovZx, reg(RAX, sz_64), reg(RCX, sz), ass, a, point);
                      break;
                    case sz_32:
                    case sz_64:
                      build_binary_op(Mov, reg(RAX, sz), reg(RCX, sz), ass,a, point);
                      break;
                    }
                    build_binary_op(Cmp, reg(RAX, sz_64), imm32(clause.tag), ass, a, point);
                    out = build_unary_op(JE, imm32(0), ass, a, point);
                } else {
                    out = build_unary_op(JMP, imm32(0), ass, a, point);
                }
                push_size(get_pos(ass), &back_positions);
                push_size(out.backlink, &back_refs);
            }

            // The 'body positions' and 'body_refs' store the inidices we need to
            // use to calculate jumps (and the bytes we need to update with those jumps)
            SizeArray body_positions = mk_size_array(syn.match.clauses.len, a);
            U64Array body_refs = mk_u64_array(syn.match.clauses.len, a);

            for (size_t i = 0; i < syn.match.clauses.len; i++) {
                // 1. Backpatch the jump so that it jumps to here
                size_t branch_pos = back_positions.data[i];
                size_t branch_ref = back_refs.data[i];

                // calc backlink offset
                size_t body_pos = get_pos(ass);
                if (body_pos - branch_pos > INT32_MAX) {
                    throw_error(point, mv_cstr_doc("Jump in match too large", a));
                } 

                set_i32_backlink(ass, branch_ref, (int32_t)(body_pos - branch_pos));

                SynClause clause = *(SynClause*)syn.match.clauses.data[i];
                PtrArray variant_types = {};

                // Wilcards don't bind, and their 'tag' should be ignored
                if (!clause.is_wildcard) {
                    variant_types = *(PtrArray*)enum_type->enumeration.variants.data[clause.tag].val;
                }

                // Bind Clause Vars 
                BindingArray arg_sizes = mk_binding_array(variant_types.len, a);
                for (size_t j = 0; j < variant_types.len; j++) {
                    Binding binder = (Binding) {
                        .sym = clause.vars.data[j],
                        .is_variable = false,
                        .size = pi_size_of(*(PiType*)variant_types.data[j]),
                        .align = pi_align_of(*(PiType*)variant_types.data[j])
                    };
                    push_binding(binder, &arg_sizes);
                }
                size_t tag_size = enum_type->enumeration.tag_size / 8;
                address_bind_enum_vars(arg_sizes, tag_size, false, env);

                generate_i(clause.body, env, ictx);

                // Generate jump to end of match expression to be backlinked later
                AsmResult out = build_unary_op(JMP, imm32(0), ass, a, point);
                push_size(get_pos(ass), &body_positions);
                push_u64(out.backlink, &body_refs);

                address_unbind_enum_vars(env);
                data_stack_shrink(env, out_size);
            }

            // Finally, backlink all jumps from the bodies to the end.
            size_t curr_pos = get_pos(ass);
            for (size_t i = 0; i < body_positions.len; i++) {
                size_t body_pos = body_positions.data[i];
                size_t body_ref = body_refs.data[i];

                if (curr_pos - body_pos > INT32_MAX) {
                    throw_error(point, mv_cstr_doc("Jump in match too large", a));
                } 

                set_i32_backlink(ass, body_ref, (int32_t)(curr_pos - body_pos));
            }

            generate_stack_move(enum_stack_size, 0, out_size, ass, a, point);

            build_binary_op(Add, reg(RSP, sz_64), imm32(enum_stack_size), ass, a, point);

            data_stack_shrink(env, enum_stack_size);
            data_stack_grow(env, out_size);
        }
        break;
    }
    case SDynamic: {
        // Create a new dynamic variable, i.e. call the C function 
        // mk_dynamic_var(size_t size, void* default_val)
        generate_i(syn.dynamic, env, ictx);

        // currently RSP = default_val
        size_t val_size = pi_size_of(*get_type(syn.dynamic, ictx.tape));

#if ABI == SYSTEM_V_64 
        // arg1 = rdi, arg2 = rsi
        build_binary_op(Mov, reg(RDI, sz_64), imm32(val_size), ass, a, point);
        build_binary_op(Mov, reg(RSI, sz_64), reg(RSP, sz_64), ass, a, point);
#elif ABI == WIN_64 
        // arg1 = rcx, arg2 = rdx
        build_binary_op(Mov, reg(RCX, sz_64), imm32(val_size), ass, a, point);
        build_binary_op(Mov, reg(RDX, sz_64), reg(RSP, sz_64), ass, a, point);
#else
#error "unknown ABI"
#endif

        // call function
        generate_c_call(mk_dynamic_var, ass, a, point);

        // Pop value off stack
        build_binary_op(Add, reg(RSP, sz_64), imm32(val_size), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        
        data_stack_grow(env, ADDRESS_SIZE);
        data_stack_shrink(env, val_size);
        break;
    }
    case SDynamicUse: {
        // TODO: check that the dynamic use handles stack alignment correctly
        generate_i(syn.use, env, ictx);

        // We now have a dynamic variable: get its' value as ptr

#if ABI == SYSTEM_V_64 
        // arg1 = rdi
        build_unary_op(Pop, reg(RDI, sz_64), ass, a, point);
#elif ABI == WIN_64 
        // arg1 = rcx
        build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
#else
#error "unknown ABI"
#endif

        // call function
        generate_c_call(get_dynamic_val, ass, a, point);

        if (is_variable_in(type, env)) {
            panic(mv_string("Not yet generating code for polymorphic dynamic use"));
        } else{
            // Now, allocate space on stack
            size_t val_size = pi_size_of(*type);
            build_binary_op(Sub, reg(RSP, sz_64), imma(pi_stack_align(val_size)), ass, a, point);
            build_binary_op(Mov, reg(RCX, sz_64), reg(RAX, sz_64), ass, a, point);

            generate_monomorphic_copy(RSP, RCX, val_size, ass, a, point);
            data_stack_shrink(env, ADDRESS_SIZE);
            data_stack_grow(env, val_size);
        }
        break;
    }
    case SDynamicSet: {
        size_t val_size = pi_size_of(*get_type(syn.dynamic_set.new_val, ictx.tape));
        generate_i(syn.dynamic_set.dynamic, env, ictx);
        generate_i(syn.dynamic_set.new_val, env, ictx);

#if ABI == SYSTEM_V_64 
        // arg1 = rdi, arg2 = rsi
        build_binary_op(Mov, reg(RDI, sz_64), rrefa(RSP, val_size, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RSI, sz_64), reg(RSP, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RDX, sz_64), imm32(val_size), ass, a, point);
#elif ABI == WIN_64 
        // arg1 = rcx, arg2 = rdx
        build_binary_op(Mov, reg(RCX, sz_64), rrefa(RSP, val_size, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RDX, sz_64), reg(RSP, sz_64), ass, a, point);
        build_binary_op(Mov, reg(R8, sz_64), imm32(val_size), ass, a, point);
#else
#error "unknown ABI"
#endif
        // call function
        generate_c_call(set_dynamic_val, ass, a, point);

        if (is_variable_in(type, env)) {
            panic(mv_string("Not yet generating code for polymorphic dynamic set"));
        } else {
            build_binary_op(Add, reg(RSP, sz_64), imm32(val_size + ADDRESS_SIZE), ass, a, point);
            data_stack_shrink(env, ADDRESS_SIZE + val_size);
        }
        break;
    }
    case SDynamicLet: {
        // TODO: check that the dynamic let handles stack alignment correctly

        // Step 1: evaluate all dynamic bindings & bind them
        for (size_t i = 0; i < syn.dyn_let_expr.bindings.len; i++) {
            DynBinding* dbind = syn.dyn_let_expr.bindings.data[i];
            size_t bind_size = pi_size_of(*get_type(dbind->expr, ictx.tape));
            generate_i(dbind->var, env, ictx);
            generate_i(dbind->expr, env, ictx);

            // Copy the value into the dynamic var
            // Currently, the stack looks like:
            // + dynamic-var-index
            //   new-value
            // VSTACK_BASE is the dynamic memory register, move it into RCX
            // Move the index into RAX
            build_binary_op(Mov, reg(RCX, sz_64), reg(DVARS_REGISTER, sz_64), ass, a, point);
            build_binary_op(Mov, reg(RAX, sz_64), rref8(RSP, bind_size, sz_64), ass, a, point);
            // RCX holds the array - we need to index it with index located in RAX
            build_binary_op(Mov, reg(RCX, sz_64), sib(RCX, RAX, 8, sz_64), ass, a, point);
            // Now we have a pointer to the value stored in RCX, swap it with
            // the value on the stack

            // TODO (check if replace with stack copy)
            generate_monomorphic_swap(RCX, RSP, bind_size, ass, a, point);
        }

        // Step 2: generate the body
        generate_i(syn.dyn_let_expr.body, env, ictx);
        size_t val_size = pi_stack_size_of(*get_type(syn.dyn_let_expr.body, ictx.tape));

        // Step 3: unwind the bindings
        //  • Store the (address of the) current dynamic value index to restore in RDX
        build_binary_op(Mov, reg(RDX, sz_64), reg(RSP, sz_64), ass, a, point);
        build_binary_op(Add, reg(RDX, sz_64), imm32(val_size), ass, a, point);

        size_t offset_size = 0;
        for (size_t i = 0; i < syn.dyn_let_expr.bindings.len; i++) {
            size_t idx = syn.dyn_let_expr.bindings.len - (i + 1);

            DynBinding* dbind = syn.dyn_let_expr.bindings.data[idx];
            size_t bind_size = pi_stack_size_of(*get_type(dbind->expr, ictx.tape));

            // Store ptr to dynamic memory (array) in RCX, and the index in RAX
            build_binary_op(Mov, reg(RCX, sz_64), reg(DVARS_REGISTER, sz_64), ass, a, point);
            build_binary_op(Mov, reg(RAX, sz_64), rref8(RDX, bind_size, sz_64), ass, a, point);
            // RCX holds the array - we need to index it with index located in RAX
            build_binary_op(Mov, reg(RCX, sz_64), sib(RCX, RAX, 8, sz_64), ass, a, point);

            // Store ptr to local value to restore in RDX 
            // TODO (check if replace with stack copy)
            generate_monomorphic_swap(RCX, RDX, bind_size, ass, a, point);
            build_binary_op(Add, reg(RDX, sz_64), imm32(bind_size + ADDRESS_SIZE), ass, a, point);

            offset_size += bind_size + ADDRESS_SIZE;
        }

        // Step 4: cleanup: pop bindings
        generate_stack_move(offset_size, 0, val_size, ass, a, point);
        build_binary_op(Add, reg(RSP, sz_64), imm32(offset_size), ass, a, point);
        data_stack_shrink(env, offset_size);
        break;
    }
    case SLet: {
        size_t bind_sz = ADDRESS_SIZE; 

        build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);

        for (size_t i = 0; i < syn.let_expr.bindings.len; i++) {
            SymSynCell elt = syn.let_expr.bindings.data[i];
            generate_i(elt.val, env, ictx);

            if (is_variable_in(get_type(elt.val, ictx.tape), env)) {
                address_bind_relative_index(elt.key, 0, env);
                bind_sz += ADDRESS_SIZE;
            } else {
                size_t stack_sz = pi_stack_size_of(*get_type(elt.val, ictx.tape));
                address_bind_relative(elt.key, 0, env);
                bind_sz += stack_sz;
            }
        }
        generate_i(syn.let_expr.body, env, ictx);

        if (is_variable_in(type, env)) {
            generate_stack_size_of(RAX, type, env, ass, a, point);

            // Grab the value of VSTACK_HEAD we pushed at the beginning - offset bind_sz + stack head 
            build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RSP, bind_sz, sz_64), ass, a, point);
            build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);

            build_binary_op(Mov, reg(R9, sz_64), rref8(RSP, 0, sz_64), ass, a, point);

            generate_poly_move(reg(VSTACK_HEAD, sz_64), reg(R9, sz_64), reg(RAX, sz_64), ass, a, point);

            // Store current index in stack return position
            build_binary_op(Mov, rref8(RSP, bind_sz, sz_64), reg(VSTACK_HEAD, sz_64), ass, a, point);
            build_binary_op(Add, reg(RSP, sz_64), imma(bind_sz), ass, a, point);
            data_stack_shrink(env, bind_sz);
        } else {
            size_t stack_sz = pi_stack_size_of(*type);
            build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rrefa(RSP, bind_sz + stack_sz - ADDRESS_SIZE, sz_64), ass, a, point);
            generate_stack_move(bind_sz, 0, stack_sz, ass, a, point);
            build_binary_op(Add, reg(RSP, sz_64), imma(bind_sz), ass, a, point);
            data_stack_shrink(env, bind_sz);
        }
        break;
    }
    case SIf: {
        // Generate the condition
        generate_i(syn.if_expr.condition, env, ictx);

        // Pop the bool into R9; compare with 0
        build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
        build_binary_op(Cmp, reg(R9, sz_8), imm8(0), ass, a, point);
        data_stack_shrink(env, ADDRESS_SIZE);

        // ---------- CONDITIONAL JUMP ----------
        // compare the value to 0
        // jump to false branch if equal to 0 -- the 32-bit immediate is a placeholder
        AsmResult out = build_unary_op(JE, imm32(0), ass, a, point);
        size_t start_pos = get_pos(ass);

        size_t jmp_loc = out.backlink;

        // ---------- TRUE BRANCH ----------
        // now, generate the code to run (if true)
        generate_i(syn.if_expr.true_branch, env, ictx);

        // Generate jump to end of false branch to be backlinked later
        out = build_unary_op(JMP, imm32(0), ass, a, point);

        // calc backlink offset
        size_t end_pos = get_pos(ass);
        if (end_pos - start_pos > INT32_MAX) {
            throw_error(point, mv_cstr_doc("Jump in conditional too large", a));
        } 

        // backlink
        set_i32_backlink(ass, jmp_loc, end_pos - start_pos);
        jmp_loc = out.backlink;
        start_pos = get_pos(ass);

        data_stack_shrink(env, is_variable_in(type, env) ? ADDRESS_SIZE : pi_stack_size_of(*type));

        // ---------- FALSE BRANCH ----------
        // Generate code for the false branch
        generate_i(syn.if_expr.false_branch, env, ictx);

        // calc backlink offset
        end_pos = get_pos(ass);
        if (end_pos - start_pos > INT32_MAX) {
            throw_error(point, mv_cstr_doc("Jump in conditional too large", a));
        } 
        set_i32_backlink(ass, jmp_loc, end_pos - start_pos);
        break;
    }
    case SCond: {
        // Generate the condition
        U64Array end_jumps = mk_u64_array(syn.cond.clauses.len, a);
        U64Array end_jump_locs = mk_u64_array(syn.cond.clauses.len, a);

        for (size_t i = 0; i < syn.cond.clauses.len; i++) {
            CondClause* clause = syn.cond.clauses.data[i];
            generate_i(clause->condition, env, ictx);

            // Pop the bool into R9; compare with 0
            build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
            build_binary_op(Cmp, reg(R9, sz_8), imm8(0), ass, a, point);
            data_stack_shrink(env, ADDRESS_SIZE);

            // ---------- JUMP TO NEXT BRANCH ----------
            // compare the value to 0
            // jump to next condition if equal to 0 -- the 32-bit immediate is a placeholder
            AsmResult out = build_unary_op(JE, imm32(0), ass, a, point);
            size_t prev_false = get_pos(ass);
            size_t prev_false_loc = out.backlink;

            // ---------- BRANCH IF TRUE ----------
            // now, generate the code to run (if true)
            generate_i(clause->branch, env, ictx);
            data_stack_shrink(env, is_variable_in(type, env) ? ADDRESS_SIZE : pi_stack_size_of(*type));

            // ---------- JUMP TO END ----------
            // Generate code for the false branch
            out = build_unary_op(JMP, imm32(0), ass, a, point);
            push_u64(get_pos(ass), &end_jumps);
            push_u64(out.backlink, &end_jump_locs);

            // Jump to here if branch was not true (continue searching for condition)
            size_t curr_pos = get_pos(ass);
            set_i32_backlink(ass, prev_false_loc, curr_pos - prev_false);
        }

        // ---------- OTHERWISE BRANCH ----------
        generate_i(syn.cond.otherwise, env, ictx);

        // All branches should jump to this point
        size_t curr_pos = get_pos(ass);
        for (size_t i = 0; i < end_jumps.len; i++) {
            set_i32_backlink(ass, end_jump_locs.data[i], curr_pos - end_jumps.data[i]);
        }
        break;
    }
    case SLabels: {
        // Labels: The code-generation for labels is as follows: 
        // 1. Push the current variable stack head ($r14)  
        // 2. Add labels to environment
        // 3. Generate expression
        // 4. For each expression:
        //  5.1 Mark Beginning of label expression
        //  6.2 Generate label expressions
        // 7. Backlink all labels.
        
        build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);

        SymbolArray labels = mk_symbol_array(syn.labels.terms.len, a);
        for (size_t i = 0; i < syn.labels.terms.len; i++)  {
            push_symbol(syn.labels.terms.data[i].key, &labels);
            sym_sarr_bind(syn.labels.terms.data[i].key, mk_size_array(4, a), &links->gotolinks);
        }

        address_start_labels(labels, env);

        // Generate the entry, together with a Jump to the end of the labels section
        //  (to be backlinked later).
        generate_i(syn.labels.entry, env, ictx);
        AsmResult out = build_unary_op(JMP, imm32(0), ass, a, point);
        size_t start_jump = out.backlink;

        SymSizeAssoc label_points = mk_sym_size_assoc(syn.labels.terms.len, a);
        SymSizeAssoc label_jumps = mk_sym_size_assoc(syn.labels.terms.len, a);

        size_t out_size = pi_stack_size_of(*type);
        for (size_t i = 0; i < syn.labels.terms.len; i++) {
            // Clear the stack offset, either from expression or previous label
            data_stack_shrink(env, out_size);
            SymPtrACell cell = syn.labels.terms.data[i];

            // Mark Label
            size_t pos = get_pos(ass);
            sym_size_bind(cell.key, pos, &label_points);
            
            SynLabelBranch* branch = cell.val;

            // Bind Label Vars 
            size_t arg_total = 0;
            SymSizeAssoc arg_sizes = mk_sym_size_assoc(branch->args.len, a);
            for (size_t i = 0; i < branch->args.len; i++) {
                size_t arg_size = pi_stack_size_of(*(PiType*)branch->args.data[i].val);
                sym_size_bind(branch->args.data[i].key, arg_size, &arg_sizes);
                arg_total += arg_size;
            }

            data_stack_grow(env,arg_total);
            address_bind_label_vars(arg_sizes, env);
            generate_i(branch->body, env, ictx);
            address_unbind_label_vars(env);

            LabelEntry lble = label_env_lookup(cell.key, env);
            if (lble.type == Err)
                throw_error(point, mv_cstr_doc("Label not found during codegen!!", a));
            data_stack_shrink(env, arg_total);

            // Copy the result down the stack
            generate_stack_move(arg_total, 0, out_size, ass, a, point);
            build_binary_op(Add, reg(RSP, sz_64), imma(arg_total), ass, a, point);

            AsmResult out = build_unary_op(JMP, imm32(0), ass, a, point);
            sym_size_bind(cell.key, out.backlink, &label_jumps);
        }

        size_t label_end = get_pos(ass);

        // We pushed the VSTACK_HEAD before running, so now we need to pop it &
        // restore the VSTACK_HEAD, accounting for if the return/expression type
        // of the labels expr is itself dynamic
        if (is_variable_in(type, env)) {
            generate_stack_size_of(RAX, type, env, ass, a, point);
            build_binary_op(Mov, reg(R9, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
            build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref32(RSP, out_size, sz_64), ass, a, point);
            build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
            generate_poly_move(reg(VSTACK_HEAD, sz_64), reg(R9, sz_64), reg(RAX, sz_64), ass, a, point);
            build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(VSTACK_HEAD, sz_64), ass, a, point);
        } else {
            build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref32(RSP, out_size, sz_64), ass, a, point);
        }

        generate_stack_move(ADDRESS_SIZE, 0, out_size, ass, a, point);
        build_binary_op(Add, reg(RSP, sz_64), imm8(ADDRESS_SIZE), ass, a, point);
        data_stack_shrink(env, ADDRESS_SIZE);

        // Backlinking the jumps 
        // ------------------------
        // Step 1: Set the start expression to jump to here
        {
            size_t backlink = start_jump;
            size_t origin = backlink + 4; // the + 4 accounts for the 4-byte immediate
            size_t dest = label_end;

            int64_t amt = dest - origin;
            if (amt < INT32_MIN || amt > INT32_MAX) panic(mv_string("Label jump too large!"));
                
            set_i32_backlink(ass, backlink, amt);
        }

        for (size_t i = 0; i < label_points.len; i++)  {
            Symbol sym = label_points.data[i].key;
            size_t dest = label_points.data[i].val;

            // Step 1: make the end of the label jump to the end of the expression.
            {
                size_t backlink = label_jumps.data[i].val;
                size_t origin = backlink + 4; // the + 4 accounts for the 4-byte immediate
                size_t dest = label_end;

                int64_t amt = dest - origin;
                if (amt < INT32_MIN || amt > INT32_MAX) panic(mv_string("Label jump too large!"));
                
                set_i32_backlink(ass, backlink, amt);
            }


            // Step 2: fill out each jump to this label.
            SizeArray* arr = sym_sarr_alookup(sym, links->gotolinks);
            if (!arr) panic(mv_string("Can't find size array when backlinking label!"));

            for (size_t i = 0; i < arr->len; i++) {
                size_t backlink = arr->data[i];
                size_t origin = backlink + 4; // the + 4 accounts for the 4-byte immediate

                int64_t amt = dest - origin;
                if (amt < INT32_MIN || amt > INT32_MAX) panic(mv_string("Label jump too large!"));
                
                set_i32_backlink(ass, backlink, amt);
            }
        }

        sym_sarr_unbindn(syn.labels.terms.len, &links->gotolinks);
        address_end_labels(env);
        break;
    }
    case SGoTo: {
        // Generating code for a goto:
        // 1. Generate args
        size_t arg_total = 0;
        for (size_t i = 0; i < syn.go_to.args.len; i++) {
            SynRef expr = syn.go_to.args.data[i];
            arg_total += pi_stack_size_of(*get_type(expr, ictx.tape));
            generate_i(expr, env, ictx);
        }

        // 2. Backlink the label
        LabelEntry lble = label_env_lookup(syn.go_to.label, env);
        if (lble.type == Ok) {
            size_t delta = lble.stack_offset - arg_total;
            SizeArray arg_offsets = mk_size_array(syn.go_to.args.len, a);
            size_t arg_offset = arg_total;
            for (size_t i = 0; i < syn.go_to.args.len; i++) {
                PiType* arg_type = get_type(syn.go_to.args.data[i], ictx.tape);
                arg_offset -= pi_stack_size_of(*arg_type);
                push_size(arg_offset, &arg_offsets);
            }

            build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref32(RSP, lble.stack_offset, sz_64), ass, a, point);

            generate_stack_move(delta, 0, arg_total, ass, a, point);
            if (delta != 0) {
                // Adjust the stack so it has the same value that one would have
                // going into a labels expression.
                // TODO handle dynamic variable unbinding (if needed!)
                build_binary_op(Add, reg(RSP, sz_64), imm32(delta), ass, a, point);
            }

            // Stack should "pretend" it pushed a value of type type and
            // consumed all args. This is so that, e.g. if this go-to is inside
            // a seq or if, the other branches of the if or the rest of the seq
            // generates assuming the correct stack offset.
            data_stack_shrink(env, arg_total);
            data_stack_grow(env, pi_stack_size_of(*type));

            AsmResult out = build_unary_op(JMP, imm32(0), ass, a, point);

            backlink_goto(syn.go_to.label, out.backlink, links, a);
        } else {
            throw_error(point, mv_cstr_doc("Label not found during codegen!!", a));
        }
        break;
    }
    case SWithReset: {
        // TODO: check that the with-reset handles stack alignment correctly
        // TODO: make sure that with-reset and reset-to handle DVARS_REGISTER and VSTACK_HEAD correctly
        //                (dynamic vars + index stack)
        // Overview of reset codegen
        // 1. Push as reset point onto the stack
        // 2. Push the ptr to reset point onto the stack - bind it

        // 3. Evaluate Expr
        // 4. Cleanup
        // 5. Insert jump - on expr completion & cleanup, goto end of expr

        // 6. Entry to handler - rework stack binding/understanding of stackstructure 
        // 7. Generate handler code
        // 8. Cleanup after handler and backlink jump from end of expr

        // Step 1.
        //-------
        AsmResult out = build_binary_op(LEA, reg(RAX, sz_64), rref32(RIP, 0, sz_64), ass, a, point); // TODO: backlink N
        size_t reset_backlink = out.backlink;
        size_t reset_instr_end = get_pos(ass);

        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        build_unary_op(Push, reg(RBP, sz_64), ass, a, point);

        // Step 2.
        //-------
        build_unary_op(Push, reg(RSP, sz_64), ass, a, point);
        data_stack_grow(env, 3*ADDRESS_SIZE);
        address_bind_relative(syn.with_reset.point_sym, 0, env);

        // Step 3.
        //--------
        generate_i(syn.with_reset.expr, env, ictx);

        // Step 4.
        //--------

        // Cleanup code for both 
        // At this point, the stack should have the appearance:
        // -- RIP for resetting to
        // -- Old RBP
        // -- Self-ptr + RSP
        // -- Out Value
        // So, the goal is do to a stack move from current RSP to current RSP - 3*ADDRESS

        size_t val_size = pi_size_of(*type);
        size_t in_val_size = pi_size_of(*syn.with_reset.in_arg_ty);
        generate_stack_move(3 * ADDRESS_SIZE, 0, val_size, ass, a, point);
        build_binary_op(Add, reg(RSP, sz_64), imm32(3 * ADDRESS_SIZE), ass, a, point);
        generate_stack_move(3 * ADDRESS_SIZE, 0, val_size, ass, a, point);

        data_stack_shrink(env, 3*ADDRESS_SIZE + val_size);
        address_pop(env);

        // Step 5.
        //--------
        out = build_unary_op(JMP, imm32(0), ass, a, point);
        size_t end_expr_link = out.backlink;
        size_t end_expr_pos = get_pos(ass);

        // Note: 
        const size_t reset_intro_pos = get_pos(ass);
        size_t dist = reset_intro_pos - reset_instr_end; 
        if (dist > INT32_MAX) {
            panic(mv_string("Reset expression jump distance too large."));
        }
        // Note: cast to uint8_t to get correct ptr arithmetic!
        *(int32_t*)((uint8_t*)get_instructions(ass).data + reset_backlink) = (int32_t)dist;

        // TODO: backlink to jump here
        // If we end up here, then we know the stacklooks like
        //     > Value (argument)  / ADRESS_SIZE
        // RSP > Continuation Mark / ADDRESS SIZE

        //----------------------------------------------------------------------
        // Handler Code begins here
        //----------------------------------------------------------------------
        // Step 6.
        //--------
        // Note: from reset-to, the stack now currently looks like
        // value 
        // Bind value + continuation mark
        data_stack_grow(env, ADDRESS_SIZE + in_val_size);
        address_bind_relative(syn.with_reset.cont_sym, 0, env);
        address_bind_relative(syn.with_reset.in_sym, 8, env);
        
        /* Symbol cont_sym; */
        /* Symbol in_sym; */
        generate_i(syn.with_reset.handler, env, ictx);
        data_stack_shrink(env, ADDRESS_SIZE + in_val_size);
        address_pop_n(2, env);

        // Step 7.
        //--------
        // At this point the stack looks like:
        //     > in-value
        //     > return-addr
        // RSP > out value
        // So do some cleanup
        // - generate_stack_move(ADDRESS_SIZE + val_size, 0, val_size, ass, ass, a, point);
        generate_stack_move(ADDRESS_SIZE + in_val_size, 0, val_size, ass, a, point);
        build_binary_op(Add, reg(RSP, sz_64), imm32(ADDRESS_SIZE + in_val_size), ass, a, point);


        // Step 8. 
        //--------
        size_t cleanup_start_pos = get_pos(ass);
        dist = cleanup_start_pos - end_expr_pos;
        if (dist > INT32_MAX) {
            throw_error(point, mv_cstr_doc("Internal error in codegen: jump distance exceeded INT32_MAX", a));
        }
        *(get_instructions(ass).data + end_expr_link) = (int32_t) dist;

        break;
    }
    case SResetTo: {
        generate_i(syn.reset_to.arg, env, ictx);
        generate_i(syn.reset_to.point, env, ictx);
        // there should how be a stack with the following:
        // > arg
        // > Ptr to reset-point

        // Step 1: take the ptr to reset-point
        build_unary_op(Pop, reg(R10, sz_64), ass, a, point);

        // Step 2: stash the current stack ptr in R9 (this will be used to copy the argument )
        build_binary_op(Mov, reg(R9, sz_64), reg(RSP, sz_64), ass, a, point);

        // Step 3: Deref return point ptr to get old RBP, RSP & RIP to jump up 
        build_binary_op(Mov, reg(RSP, sz_64), rref8(R10, -8, sz_64), ass, a, point);
        build_unary_op(Pop, reg(RBP, sz_64), ass, a, point);
        build_unary_op(Pop, reg(RDI, sz_64), ass, a, point); //RDI = jump dest!

        // Step 4: Copy the argument onto the (new) stack.
        PiType* arg_type = get_type(syn.reset_to.arg, ictx.tape);
        size_t asize = pi_size_of(*arg_type);
        build_binary_op(Sub, reg(RSP, sz_64), imm32(asize), ass, a, point);
        // TODO (check if replace with stack copy)
        generate_monomorphic_copy(RSP, R9, asize, ass, a, point);

        // Step 5: Long Jump (call) register
        build_unary_op(Call, reg(RDI, sz_64), ass, a, point);

        // Address environment bookkeeping: shrink the stack appropriately
        data_stack_shrink(env,
                          pi_size_of(*get_type(syn.reset_to.arg, ictx.tape))
                          + pi_size_of(*get_type(syn.reset_to.point, ictx.tape)));
        data_stack_grow(env, pi_size_of(*type));

        break;
    }
    case SSequence: {
        build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);

        size_t bind_sz = 0; 
        for (size_t i = 0; i < syn.sequence.elements.len; i++) {
            SeqElt* elt = syn.sequence.elements.data[i];
            generate_i(elt->expr, env, ictx);

            if (elt->is_binding && i + 1 != syn.sequence.elements.len) {
                if (is_variable_in(get_type(elt->expr, ictx.tape), env)) {
                    address_bind_relative_index(elt->symbol, 0, env);
                    bind_sz += ADDRESS_SIZE;
                } else {
                    size_t stack_sz = pi_stack_size_of(*get_type(elt->expr, ictx.tape));
                    address_bind_relative(elt->symbol, 0, env);
                    bind_sz += stack_sz;
                }
            }

            // Remember: We do not pop off the stack if this is
            // a) a binding (hence this is an else) 
            // b) the last value in the sequence (as this value is preserved)
            else if (i + 1 != syn.sequence.elements.len) {
                if (is_variable_in(get_type(elt->expr, ictx.tape), env)) {
                    generate_stack_size_of(RAX, get_type(elt->expr, ictx.tape), env, ass, a, point);
                    build_binary_op(Add, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);
                    build_binary_op(Add, reg(RSP, sz_64), imma(ADDRESS_SIZE), ass, a, point);
                    data_stack_shrink(env, ADDRESS_SIZE);
                } else {
                    size_t stack_sz = pi_stack_size_of(*get_type(elt->expr, ictx.tape));
                    build_binary_op(Add, reg(RSP, sz_64), imma(stack_sz), ass, a, point);
                    data_stack_shrink(env, stack_sz);
                }
            }
            
        }
        if (is_variable_in(type, env)) {
            generate_stack_size_of(RAX, type, env, ass, a, point);

            // Grab the value of VSTACK_HEAD we pushed at the beginning - offset bind_sz + stack head 
            build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RSP, bind_sz + ADDRESS_SIZE, sz_64), ass, a, point);
            build_binary_op(Sub, reg(VSTACK_HEAD, sz_64), reg(RAX, sz_64), ass, a, point);

            build_binary_op(Mov, reg(R9, sz_64), rref8(RSP, 0, sz_64), ass, a, point);

            generate_poly_move(reg(VSTACK_HEAD, sz_64), reg(R9, sz_64), reg(RAX, sz_64), ass, a, point);

            // Store current index in stack return position
            generate_stack_move(bind_sz, 0, ADDRESS_SIZE, ass, a, point);
            build_binary_op(Add, reg(RSP, sz_64), imma(bind_sz + ADDRESS_SIZE), ass, a, point);
            data_stack_shrink(env, bind_sz + ADDRESS_SIZE);
        } else {
            size_t stack_sz = pi_stack_size_of(*type);
            build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref32(RSP, bind_sz + stack_sz, sz_64), ass, a, point);
            generate_stack_move(bind_sz + ADDRESS_SIZE, 0, stack_sz, ass, a, point);
            build_binary_op(Add, reg(RSP, sz_64), imm32(bind_sz + ADDRESS_SIZE), ass, a, point);
            data_stack_shrink(env, bind_sz + ADDRESS_SIZE);
        }
        break;
    }
    case SIs:
        generate_i(syn.is.val, env, ictx);
        break;
    case SInTo:
        generate_i(syn.into.val, env, ictx);
        break;
    case SOutOf:
        generate_i(syn.out_of.val, env, ictx);
        break;
    case SName:
        generate_i(syn.name.body, env, ictx);
        break;
    case SUnName:
        generate_i(syn.unname, env, ictx);
        break;
    case SWiden:
        if (is_variable_in(type, env)) {
            // TODO: throw error with range/report in typecheck phase?
            panic(mv_string("Can't generate code for polymorphic-widen"));
        }

        // TODO (BUG): appropriately widen (sign-extend/double broaden)
        generate_i(syn.widen.val, env, ictx);
        if (get_type(syn.widen.val, ictx.tape)->prim < UInt_8) {
            // is signed, 
            panic(mv_string("can't widen signed ints yet!"));
        } else if (get_type(syn.widen.val, ictx.tape)->prim < Float_32) {
            // Is unsigned, so the movzx instruction will do:
            switch (get_type(syn.widen.val, ictx.tape)->prim) {
            case UInt_8:
                // Use MovZx (only available for bytes + words)
                build_binary_op(Mov, reg(RAX, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
                build_binary_op(MovZx, reg(RCX, sz_64), reg(RAX, sz_8), ass, a, point);
                build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(RCX, sz_64), ass, a, point);
                break;
            case UInt_16:
                // Use MovZx (only available for bytes + words)
                build_binary_op(Mov, reg(RAX, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
                build_binary_op(MovZx, reg(RCX, sz_64), reg(RAX, sz_16), ass, a, point);
                build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(RCX, sz_64), ass, a, point);
                break;
            case UInt_32:
                // In the case of 32-bit registers, moving a 32-bit register
                // into a 32-bit register does the zero-elimination 
                build_binary_op(Mov, reg(RAX, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
                build_binary_op(Mov, reg(RCX, sz_32), reg(RAX, sz_32), ass, a, point);
                build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(RCX, sz_64), ass, a, point);
                break;
            case UInt_64:
                // Widening from U64 to U64 = no-op
                break;
            default:
                panic(mv_string("impossible code path"));
            }

        } else {
            panic(mv_string("can't widen this yet!"));
        }

        break;
    case SNarrow:
        if (is_variable_in(type, env)) {
            // TODO: throw error with range/report in typecheck phase?
            panic(mv_string("Can't generate code for polymorphic-narrow"));
        }
        generate_i(syn.narrow.val, env, ictx);
        // TODO: bounds check?
        // TODO: if signed -ve => 0??

        // Check if we are doing a F64 -> F32 narrowing
        if (type->sort == TPrim && type->prim == Float_32 &&
            get_type(syn.narrow.val, ictx.tape)->sort == TPrim &&
            get_type(syn.narrow.val, ictx.tape)->prim == Float_64) {
            build_binary_op(CvtSD2SS, reg(XMM0, sz_32), rref8(RSP, 0, sz_64), ass, a, point);
            build_binary_op(MovSS, rref8(RSP, 0, sz_32), reg(XMM0, sz_32), ass, a, point);
        }

        PiType* source_type = get_type(syn.narrow.val, ictx.tape);
        if (type->sort == TPrim &&
            (type->prim == Float_32 || type->prim == Float_64) &&
            source_type->sort == TPrim &&
            (source_type->prim == Int_32 || source_type->prim == Int_64)) {
            BinaryOp conversion = type->prim == Float_32 ? CvtSI2SS : CvtSI2SD;
            LocationSize source_size = source_type->prim == Int_32 ? sz_32 : sz_64;
            LocationSize dest_size = type->prim == Float_32 ? sz_32 : sz_64;
            build_binary_op(conversion, reg(XMM0, dest_size),
                            rref8(RSP, 0, source_size), ass, a, point);
            if (type->prim == Float_32) {
                build_binary_op(MovSS, rref8(RSP, 0, sz_32), reg(XMM0, sz_32), ass, a, point);
            } else {
                build_binary_op(MovSD, rref8(RSP, 0, sz_64), reg(XMM0, sz_64), ass, a, point);
            }
        }
        break;
    case SSizeOf: {
        generate_size_of(RAX, get_syntax(syn.size, ictx.tape).type_val, env, ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        break;
    }
    case SAlignOf: {
        generate_align_of(RAX, get_syntax(syn.size, ictx.tape).type_val, env, ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        break;
    }
    case SOffsetOf: {
        PiType* struct_type = strip_type(get_syntax(syn.offset_of.body, ictx.tape).type_val);
        generate_offset_of(RAX, syn.offset_of.field, struct_type->structure.fields, env, ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        break;
    }
    case SDynAlloc: {
        // TODO: check size/provide overflow error?
        generate_i(syn.size, env, ictx);
        build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
        build_unary_op(Push, reg(DMEM_REGISTER, sz_64), ass, a, point);
        build_binary_op(Add, reg(DMEM_REGISTER, sz_64), reg(RAX, sz_64), ass, a, point);
        break;
    }
    case SCheckedType: {
        build_binary_op(Mov, reg(R9, sz_64), imm64((uint64_t)syn.type_val), ass, a, point);
        build_unary_op(Push, reg(R9, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        break;
    }
    case SProcType: {
        // Generate proc type: start by malloc'ing size for args
        size_t args_size = (syn.proc_type.implicits.len + syn.proc_type.args.len) * ADDRESS_SIZE;
        generate_tmp_malloc(reg(RAX, sz_64), imm32(args_size), ass, a, point);
        build_binary_op(Mov, reg(RCX, sz_64), imm32(0), ass, a, point);

        for (size_t i = 0; i < syn.proc_type.implicits.len; i++) {
            SynRef impl = syn.proc_type.implicits.data[i];
            // Second, generate & move the type (note: stash & pop RCX)
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, 2*ADDRESS_SIZE);
            generate_i(impl, env, ictx);

            data_stack_shrink(env, 3*ADDRESS_SIZE);
            build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);

            build_binary_op(Mov, sib(RAX, RCX, 8, sz_64), reg(R9, sz_64), ass, a, point);

            // Now, incremenet index by 1
            build_binary_op(Add, reg(RCX, sz_64), imm32(1), ass, a, point);
        }
        for (size_t i = 0; i < syn.proc_type.args.len; i++) {
            SynRef arg = syn.proc_type.args.data[i];

            // Second, generate & move the type (note: stash & pop RCX)
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, 2*ADDRESS_SIZE);
            generate_i(arg, env, ictx);

            data_stack_shrink(env, 3*ADDRESS_SIZE);
            build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);

            build_binary_op(Mov, sib(RAX, RCX, 8, sz_64), reg(R9, sz_64), ass, a, point);

            // Now, incremenet index by 1
            build_binary_op(Add, reg(RCX, sz_64), imm32(1), ass, a, point);
        }
        // Stash RAX
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        generate_i(syn.proc_type.return_type, env, ictx);
        data_stack_shrink(env, 2*ADDRESS_SIZE);
        build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
        build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);

        // Finally, generate function call to make type
        gen_mk_proc_ty(reg(RAX, sz_64), imm32(syn.proc_type.implicits.len),
                       imm32(syn.proc_type.args.len),
                       reg(RAX, sz_64), reg(R9, sz_64), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);

        break;
    }
    case STileType: {
        // TODO: account for SIMD alignment
        // TODO: account for polymorphism
        generate_tmp_malloc(reg(RAX, sz_64), imm32(syn.array_type.dimensions.len * sizeof(Dimension)), ass, a, point);
        build_binary_op(Mov, reg(RCX, sz_64), imm32(0), ass, a, point);

        for (size_t i = 0; i < syn.proc_type.args.len; i++) {
            uint64_t arg = syn.array_type.dimensions.data[i];
            // TODO: check dimension can fit
            // Set dimension

            // Move false (not uvar)
            build_binary_op(Mov, reg(R9, sz_64), imm32(0), ass, a, point);
            build_binary_op(Mov, sib(RAX, RCX, 8, sz_64), reg(R9, sz_64), ass, a, point);
            build_binary_op(Add, reg(RCX, sz_64), imm8(1), ass, a, point);

            // Move dimension (val)
            build_binary_op(Mov, reg(R9, sz_64), imm32(arg), ass, a, point);
            build_binary_op(Mov, sib(RAX, RCX, 8, sz_64), reg(R9, sz_64), ass, a, point);
            build_binary_op(Add, reg(RCX, sz_64), imm8(1), ass, a, point);
        }
        // Stash the dimension array data
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        generate_i(syn.array_type.element, env, ictx);
        build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
        build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
        data_stack_shrink(env, 2 * ADDRESS_SIZE);

        // Finally, generate function call to make type
        gen_mk_array_ty(reg(RAX, sz_64), imm32(syn.array_type.dimensions.len), reg(RAX, sz_64), reg(R9, sz_64), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);

        break;
        break;
    }
    case SStructType: {
        // Generate struct type: for each element of the struct type
        // First, malloc enough data for the array:
        generate_tmp_malloc(reg(RAX, sz_64), imm32(syn.struct_type.fields.len * 3 * ADDRESS_SIZE), ass, a, point);
        build_binary_op(Mov, reg(RCX, sz_64), imm32(0), ass, a, point);

        for (size_t i = 0; i < syn.struct_type.fields.len; i++) {
            SymSynCell field = syn.struct_type.fields.data[i];
            // First, move the field name
            build_binary_op(Mov, sib8(RAX, RCX, 8, 0, sz_64), imm32(field.key.name), ass, a, point);
            build_binary_op(Mov, sib8(RAX, RCX, 8, 8, sz_64), imm32(field.key.did), ass, a, point);

            // Second, generate & move the type (note: stash & pop RCX)
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, 2*ADDRESS_SIZE);
            generate_i(field.val, env, ictx);

            data_stack_shrink(env, 3*ADDRESS_SIZE);
            build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);

            build_binary_op(Mov, sib8(RAX, RCX, 8, 16, sz_64), reg(R9, sz_64), ass, a, point);

            // Now, incremenet index by 3 (to account for struct size!)
            build_binary_op(Add, reg(RCX, sz_64), imm32(3), ass, a, point);
        }

        // Finally, generate function call to make type
        gen_mk_struct_ty(reg(RAX, sz_64), imm32(syn.struct_type.fields.len), reg(RAX, sz_64), syn.struct_type.packed, ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        break;
    }
    case SEnumType: {
        // Generate enum type: malloc array for enum
        // First, malloc enough data for the array:
        generate_tmp_malloc(reg(RAX, sz_64), imm32(syn.enum_type.variants.len * 3 * ADDRESS_SIZE), ass, a, point);
        build_binary_op(Mov, reg(RCX, sz_64), imm32(0), ass, a, point);

        for (size_t i = 0; i < syn.enum_type.variants.len; i++) {
            SymPtrCell field = syn.enum_type.variants.data[i];
            // First, move the field name
            build_binary_op(Mov, sib8(RAX, RCX, 8, 0, sz_64), imm32(field.key.name), ass, a, point);
            build_binary_op(Mov, sib8(RAX, RCX, 8, 8, sz_64), imm32(field.key.did), ass, a, point);

            // Second, generate & variant (note: stash & pop RCX)
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, 2*ADDRESS_SIZE);

            SynArray variant = *(SynArray*)field.val;
            generate_tmp_malloc(reg(RAX, sz_64), imm32(variant.len * ADDRESS_SIZE), ass, a, point);
            build_binary_op(Mov, reg(RCX, sz_64), imm32(0), ass, a, point);

            for (size_t i = 0; i < variant.len; i++) {

                build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
                build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
                data_stack_grow(env, 2*ADDRESS_SIZE);

                generate_i(variant.data[i], env, ictx);

                data_stack_shrink(env, 3*ADDRESS_SIZE);
                build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
                build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
                build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);

                build_binary_op(Mov, sib(RAX, RCX, 8, sz_64), reg(R9, sz_64), ass, a, point);

                // Now, incremenet index
                build_binary_op(Add, reg(RCX, sz_64), imm32(1), ass, a, point);
            }

            // The variant was just stored in RAX, move it to R9
            build_binary_op(Mov, reg(R9, sz_64), reg(RAX, sz_64), ass, a, point);

            build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
            data_stack_shrink(env, 2*ADDRESS_SIZE);

            build_binary_op(Mov, sib8(RAX, RCX, 8, 16, sz_64), reg(R9, sz_64), ass, a, point);

            // Now, incremenet index by 3 (to account for ptr + symbol)
            build_binary_op(Add, reg(RCX, sz_64), imm32(3), ass, a, point);
        }

        // Finally, generate function call to make type
        gen_mk_enum_ty(reg(RAX, sz_64), syn.enum_type, syn.enum_type.tag_size, reg(RAX, sz_64), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        break;
    }
    case SFlagsType: {
        gen_mk_flags_ty(reg(RAX, sz_64), syn.flags_type.size, syn.flags_type.flags, ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        break;
    }
    case SResetType:
        generate_i(syn.reset_type.in, env, ictx);
        generate_i(syn.reset_type.out, env, ictx);
        gen_mk_reset_ty(ass, a, point);
        data_stack_shrink(env, ADDRESS_SIZE);
        break;
    case SDynamicType:
        generate_i(syn.dynamic_type, env, ictx);
        gen_mk_dynamic_ty(ass, a, point);
        break;
    case SAllType:
        // Forall type structure: (array symbol) body
        for (size_t i = 0; i < syn.bind_type.bindings.len; i++) {
            address_bind_type(syn.bind_type.bindings.data[i].key, env);
        }
        SymbolArray syms = mk_symbol_array(syn.bind_type.bindings.len, a);
        for (size_t i = 0; i < syn.bind_type.bindings.len; i++) {
            SymPtrCell cell = syn.bind_type.bindings.data[i];
            push_symbol(cell.key, &syms);
            generate_i(*(SynRef*)cell.val, env, ictx);
        }
        generate_i(syn.bind_type.body, env, ictx);

        gen_mk_forall_ty(syms, ass, a, point);
        data_stack_shrink(env, ADDRESS_SIZE * syn.bind_type.bindings.len);
        address_pop_n(syn.bind_type.bindings.len, env);
        break;
    case SSealedType: {
        for (size_t i = 0; i < syn.sealed_type.vars.len; i++) {
            address_bind_type(syn.bind_type.bindings.data[i].key, env);
        }

        generate_tmp_malloc(reg(RAX, sz_64), imm32(syn.sealed_type.implicits.len * ADDRESS_SIZE), ass, a, point);
        build_binary_op(Mov, reg(RCX, sz_64), imm32(0), ass, a, point);

        for (size_t i = 0; i < syn.sealed_type.implicits.len; i++) {
            SynRef arg = syn.sealed_type.implicits.data[i];

            // Second, generate & move the type (note: stash & pop RCX)
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, 2*ADDRESS_SIZE);
            generate_i(arg, env, ictx);

            data_stack_shrink(env, 3*ADDRESS_SIZE);
            build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);

            build_binary_op(Mov, sib(RAX, RCX, 8, sz_64), reg(R9, sz_64), ass, a, point);

            // Now, incremenet index by 1
            build_binary_op(Add, reg(RCX, sz_64), imm32(1), ass, a, point);
        }

        // Stash RAX
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);
        generate_i(syn.sealed_type.body, env, ictx);
        data_stack_shrink(env, 2*ADDRESS_SIZE);

        gen_mk_sealed_ty(syn.sealed_type.vars, imm32(syn.sealed_type.implicits.len), ass, a, point);
        address_pop_n(syn.sealed_type.vars.len, env);
        data_stack_grow(env, ADDRESS_SIZE);
        break;
    }
    case STypeFamily: {
        // Family type structure: (array symbol) body
        SymbolArray syms = mk_symbol_array(syn.bind_type.bindings.len, a);
        for (size_t i = 0; i < syn.bind_type.bindings.len; i++) {
            SymPtrCell cell = syn.bind_type.bindings.data[i];
            address_bind_type(cell.key, env);
            push_symbol(cell.key, &syms);
            generate_i(*(SynRef*)cell.val, env, ictx);
        }
        generate_i(syn.bind_type.body, env, ictx);
        gen_mk_fam_ty(syms, ass, a, point);
        data_stack_shrink(env, syn.bind_type.bindings.len * ADDRESS_SIZE);
        address_pop_n(syn.bind_type.bindings.len, env);
        break;
    }
    case SKind: {
        for (size_t i = 0; i < syn.kind_type.params.len; i++) {
            generate_i(syn.kind_type.params.data[i], env, ictx);
        }
        generate_i(syn.kind_type.body, env, ictx);
        gen_mk_kind_ty(syn.kind_type.params.len, ass, a, point);
        data_stack_shrink(env, syn.kind_type.params.len * ADDRESS_SIZE);
        break;
    }
    case SLiftCType: {
        generate_i(syn.c_type, env, ictx);
        gen_mk_c_ty(ass, a, point);
        // Now, the type lies atop the stack, and we must pop the ctype out from
        // under it
        size_t cts = pi_stack_size_of(*get_type(syn.c_type, ictx.tape));

        // TODO (IMPROVEMENT) this assumes address-size == 64 bits 
        build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);
        build_binary_op(Add, reg(RSP, sz_64), imm32(cts), ass, a, point);
        build_unary_op(Push, reg(RCX, sz_64), ass, a, point);

        data_stack_shrink(env, cts - ADDRESS_SIZE);
        break;
    }
    case SNamedType: {
        build_binary_op(Mov, reg(RAX, sz_64), imm64(syn.named_type.name.did), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RAX, sz_64), imm64(syn.named_type.name.name), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, sizeof(Symbol));

        address_bind_type(syn.named_type.name, env);
        generate_i(syn.named_type.body, env, ictx);
        gen_mk_named_ty(ass, a, point);
        data_stack_shrink(env, sizeof(Symbol));
        address_pop(env);
        break;
    }
    case SDistinctType: {
        build_binary_op(Mov, reg(RAX, sz_64), imm64(syn.distinct_type.name.did), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RAX, sz_64), imm64(syn.distinct_type.name.name), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, sizeof(Symbol));

        address_bind_type(syn.distinct_type.name, env);
        generate_i(syn.distinct_type.body, env, ictx);
        gen_mk_distinct_ty(ass, a, point);
        data_stack_shrink(env, sizeof(Symbol));
        address_pop(env);
        break;
    }
    case SOpaqueType: {
        build_binary_op(Mov, reg(RAX, sz_64), imm64(syn.opaque_type.name.did), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RAX, sz_64), imm64(syn.opaque_type.name.name), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, sizeof(Symbol));

        address_bind_type(syn.opaque_type.name, env);
        generate_i(syn.opaque_type.body, env, ictx);
        gen_mk_opaque_ty(ass, a, point);
        data_stack_shrink(env, sizeof(Symbol));
        address_pop(env);
        break;
    }
    case STraitType: {
        // Generate trait type: first bind relevant variables
        address_bind_type(syn.trait.name, env);
        for (size_t i = 0; i < syn.trait.vars.len; i++) {
            address_bind_type(syn.trait.vars.data[i].key, env);
        }

        // First, malloc enough data for the array:
        generate_tmp_malloc(reg(RAX, sz_64), imm32(syn.trait.implicit_fields.len * (sizeof(Symbol) + ADDRESS_SIZE)), ass, a, point);
        build_binary_op(Mov, reg(RCX, sz_64), imm32(0), ass, a, point);

        for (size_t i = 0; i < syn.trait.implicit_fields.len; i++) {
            SymSynCell field = syn.trait.implicit_fields.data[i];
            // First, move the field name
            build_binary_op(Mov, sib8(RAX, RCX, 8, 0, sz_64), imm32(field.key.name), ass, a, point);
            build_binary_op(Mov, sib8(RAX, RCX, 8, 8, sz_64), imm32(field.key.did), ass, a, point);

            // Second, generate & move the type (note: stash & pop RCX)
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, 2*ADDRESS_SIZE);
            generate_i(field.val, env, ictx);

            data_stack_shrink(env, 3*ADDRESS_SIZE);
            build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);

            build_binary_op(Mov, sib8(RAX, RCX, 8, 16, sz_64), reg(R9, sz_64), ass, a, point);

            // Now, incremenet index by 3 (to account for trait size!)
            build_binary_op(Add, reg(RCX, sz_64), imm32(3), ass, a, point);
        }
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);

        // First, malloc enough data for the array:
        generate_tmp_malloc(reg(RAX, sz_64), imm32(syn.trait.fields.len * (sizeof(Symbol) + ADDRESS_SIZE)), ass, a, point);
        build_binary_op(Mov, reg(RCX, sz_64), imm32(0), ass, a, point);

        for (size_t i = 0; i < syn.trait.fields.len; i++) {
            SymSynCell field = syn.trait.fields.data[i];
            // First, move the field name
            build_binary_op(Mov, sib8(RAX, RCX, 8, 0, sz_64), imm32(field.key.name), ass, a, point);
            build_binary_op(Mov, sib8(RAX, RCX, 8, 8, sz_64), imm32(field.key.did), ass, a, point);

            // Second, generate & move the type (note: stash & pop RCX)
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, 2*ADDRESS_SIZE);
            generate_i(field.val, env, ictx);

            data_stack_shrink(env, 3*ADDRESS_SIZE);
            build_unary_op(Pop, reg(R9, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RAX, sz_64), ass, a, point);
            build_unary_op(Pop, reg(RCX, sz_64), ass, a, point);

            build_binary_op(Mov, sib8(RAX, RCX, 8, 16, sz_64), reg(R9, sz_64), ass, a, point);

            // Now, incremenet index by 3 (to account for trait size!)
            build_binary_op(Add, reg(RCX, sz_64), imm32(3), ass, a, point);
        }
        build_unary_op(Pop, reg(R11, sz_64), ass, a, point);
        data_stack_shrink(env, ADDRESS_SIZE);

        // Finally, generate function call to make type
        SymbolArray arr = mk_symbol_array(syn.trait.vars.len, a);
        for (size_t i = 0; i < syn.trait.vars.len; i++) {
            push_symbol(syn.trait.vars.data[i].key, &arr);
        }
        gen_mk_trait_ty(syn.trait.name, arr, reg(RAX, sz_64),
                        imm32(syn.trait.implicit_fields.len), reg(R11, sz_64),
                        imm32(syn.trait.fields.len), reg(RAX, sz_64),
                        ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
        data_stack_grow(env, ADDRESS_SIZE);

        address_pop_n(syn.trait.vars.len + 1, env);
        break;
    }

    case SReinterpret:
        // reinterpret has no associated codegen
        generate_i(syn.reinterpret.body, env, ictx);
        break;
    case SConvert: {
        if (syn.convert.from_native) {
            void* cfn = *(void**)const_fold(syn.convert.body, env, ictx);
            void* proc_address = get_instructions(target.code_aux).data;
            proc_address += get_instructions(target.code_aux).len;

            // Generate procedure value (push the address onto the stack)
            AsmResult out = build_binary_op(Mov, reg(RAX, sz_64), imm64((uint64_t)proc_address), ass, a, point);
            backlink_code(target, out.backlink, links);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);

            // Now, change the target and the assembler, such that code is now
            // generated in the 'code segment'. Then, generate the function body
            ass = target.code_aux;
            target.target = target.code_aux;
            ictx.target = target;

            bd_convert_c_fn(cfn, &get_type(syn.convert.body, ictx.tape)->c_type, type, ass, a, point);
        } else {
            panic(mv_string("Cannot yet convert pico value to c value."));
        }
        break;
    }
    case STypeOf: {
        build_binary_op(Mov, reg(R9, sz_64), imm64((uint64_t)get_type(syn.type_of, ictx.tape)), ass, a, point);
        build_unary_op(Push, reg(R9, sz_64), ass, a, point);
        data_stack_grow(env, pi_size_of(*type));
        break;
    }
    case SQuote: {
        // Setup: push the memory address (in data) of the Syntax value into stack.
        AsmResult out = build_binary_op(Mov, reg(RAX, sz_64), imm64(0), ass, a, point);
        backlink_data(target, out.backlink, links);

        // Now copy the entire concrete syntax tree into the data-segment,
        // setting allocators to null
        add_rawtree(syn.quoted, target, links);

        build_binary_op(Sub, reg(RSP, sz_64), imm8(sizeof(RawTree)), ass, a, point);
        for (size_t i = 0; i < sizeof(RawTree); i += sizeof(uint64_t)) {
            build_binary_op(Mov, reg(RCX, sz_64), rref8(RAX, i, sz_64), ass, a, point);
            build_binary_op(Mov, rref8(RSP, i, sz_64), reg(RCX, sz_64), ass, a, point);
        }
        data_stack_grow(env, pi_stack_size_of(*type));
        break;
    }
    case SCapture: {
        // Setup: push the memory address (in data) of the Syntax value into stack.
        AsmResult out = build_binary_op(Mov, reg(RAX, sz_64), imm64(0), ass, a, point);
        backlink_data(target, out.backlink, links);

        RawTree raw = (RawTree) {
          .type = RawAtom,
          .atom = (Atom) {
              .type = ACapture,
              .capture = (Capture) {
                  .type = syn.capture.type,
                  .value = syn.capture.value,
              }
          },
        };
        // Now copy the entire concrete syntax tree into the data-segment,
        // setting allocators to null
        add_rawtree(raw, target, links);

        build_binary_op(Sub, reg(RSP, sz_64), imm8(sizeof(RawTree)), ass, a, point);
        for (size_t i = 0; i < sizeof(RawTree); i += sizeof(uint64_t)) {
            build_binary_op(Mov, reg(RCX, sz_64), rref8(RAX, i, sz_64), ass, a, point);
            build_binary_op(Mov, rref8(RSP, i, sz_64), reg(RCX, sz_64), ass, a, point);
        }
        data_stack_grow(env, pi_stack_size_of(*type));
        break;
    }
    case SDescribe: {
        Environment* base = get_addr_base(env);
        EnvEntry entry = {};

        if (syn.to_describe.is_path) {
            if (syn.to_describe.path.len == 0) panic(mv_string("unexepcted empty path provided to describe"));

            entry = env_lookup(syn.to_describe.path.data[0], base);
            for (size_t i = 1; i < syn.to_describe.path.len; i++) {
                if (!entry.is_module && i + 1 != syn.to_describe.path.len) {
                    throw_error(point, mv_cstr_doc("Non-module in path to describe.", a));
                }
                ModuleEntry* mentry = get_def_external(syn.to_describe.path.data[i].name, entry.value);
                if (mentry) {
                    entry.is_module = mentry->is_module;
                    entry.value = mentry->value;
                    entry.type = &mentry->type;
                } else {
                    throw_error(point, mv_cstr_doc("Unknown symbol in path to describe.", a));
                }
            }
        } else {
            entry.is_module = false;
            entry.value = syn.to_describe.abvar.value;
            entry.type = syn.to_describe.abvar.type;
            entry.source = syn.to_describe.abvar.source;
        }
        String immediate;

        if (entry.success == Ok) {
          if (entry.is_module) {
              NameArray syms = get_defined_symbols(entry.value, a);
              PtrArray lines = mk_ptr_array(syms.len + 8, a);
              {
                  PtrArray moduledesc = mk_ptr_array(2, a);
                  String m_name = name_to_string(module_name(entry.value), a);
                  push_ptr(mk_str_doc(mv_string("Module: "), a), &moduledesc);
                  push_ptr(mk_str_doc(m_name, a), &moduledesc);
                  push_ptr(mv_sep_doc(moduledesc, a), &lines);
              }
              push_ptr(mk_str_doc(mv_string("────────────────────────────────────────────"), a), &lines);

              for (size_t i = 0; i < syms.len; i++) {
                  Name name = syms.data[i];
                  ModuleEntry* mentry = get_def_external(name, entry.value);
                  if (mentry) {
                      PtrArray desc = mk_ptr_array(3, a);
                      if (mentry->is_module) {
                          push_ptr(mk_str_doc(mv_string("Module"), a), &desc);
                          push_ptr(mk_str_doc(name_to_string(name, a), a), &desc);
                      } else {
                          push_ptr(mk_str_doc(name_to_string(name, a), a), &desc);
                          push_ptr(mk_str_doc(mv_string(":"), a), &desc);
                          push_ptr(mv_nest_doc(2, pretty_type(&mentry->type, default_ptp, a), a), &desc);
                      }
                      push_ptr(mv_hsep_doc(desc, a), &lines);
                  } else {
                      // TODO: report error - exported symbol not in module?
                  }
              }

              push_ptr(mk_str_doc(mv_string("────────────────────────────────────────────\n"), a), &lines);

              Document* doc = mv_grouped_vsep_doc(lines, a);
              immediate = doc_to_str(doc, 80, a);

          } else {
              PtrArray lines = mk_ptr_array(8, a);
              if (syn.to_describe.is_path) {
                  PtrArray header = mk_ptr_array(syn.to_describe.path.len + 1, a);
                  push_ptr(mk_str_doc(mv_string("Path: "), a), &header);
                  for (size_t i = 0; i < syn.to_describe.path.len; i++) {
                      push_ptr(mk_str_doc(symbol_to_string(syn.to_describe.path.data[i], a), a), &header);
                  }
                  push_ptr(mv_sep_doc(header, a), &lines);
              }
              push_ptr(mk_str_doc(mv_string("────────────────────────────────────────────"), a), &lines);
              {
                  PtrArray moduledesc = mk_ptr_array(2, a);
                  String m_name = name_to_string(module_name(entry.source), a);
                  push_ptr(mk_str_doc(mv_string("Source Module:"), a), &moduledesc);
                  push_ptr(mk_str_doc(m_name, a), &moduledesc);
                  push_ptr(mv_sep_doc(moduledesc, a), &lines);
              }
              {
                  PtrArray typedesc = mk_ptr_array(2, a);
                  push_ptr(mk_str_doc(mv_string("Type:"), a), &typedesc);
                  push_ptr(pretty_type(entry.type, default_ptp, a), &typedesc);
                  push_ptr(mv_sep_doc(typedesc, a), &lines);
              }
              {
                  PtrArray valdesc = mk_ptr_array(2, a);
                  push_ptr(mk_str_doc(mv_string("Value:"), a), &valdesc);
                  PrettyValParams params = default_pvp;
                  params.type.show_named = true;
                  push_ptr(pretty_pi_value(entry.value, entry.type, params, a), &valdesc);
                  push_ptr(mv_sep_doc(valdesc, a), &lines);
              }

              // end line
              push_ptr(mk_str_doc(mv_string("────────────────────────────────────────────\n"), a), &lines);

              Document* doc = mv_grouped_vsep_doc(lines, a);
              immediate = doc_to_str(doc, 120, a);
          }
        } else {
            immediate = mv_string("Local variable.");
        }

        if (immediate.memsize > UINT32_MAX) 
            throw_error(point, mv_cstr_doc("Codegen: String literal length must fit into less than 32 bits", a));

        // Push the string onto the stack
        // '0' is used as a placeholder, as the correct address will be
        // substituted when backlinking!
        AsmResult out = build_binary_op(Mov, reg(RAX, sz_64), imm64(0), ass, a, point);

        // Backlink the data & copy the bytes into the data-segment.
        backlink_data(target, out.backlink, links);
        push_u64(target.data_aux->len, &links->links.data_starts);
        add_u8_chunk(immediate.bytes, immediate.memsize, target.data_aux);

        build_unary_op(Push, imm32(immediate.memsize), ass, a, point);
        build_unary_op(Push, reg(RAX, sz_64), ass, a, point);

        data_stack_grow(env, pi_stack_size_of(*type));
        break;
    }
    case SDevAnnotation: {
        if (syn.dev.flags & DBGenerate)
            debug_break();

        size_t current_loc = get_pos(ass);
        generate_i(syn.dev.inner, env, ictx);

        if (syn.dev.flags & DPGenerate) {

            U8Array instrs = get_instructions(ass);
            PtrArray nodes = mk_ptr_array(4 + (instrs.len - current_loc), a);

            st_write_string(mv_string("Developer Debug Aid: Generated section (bytes "), get_stdout_stream());
            st_write_string(string_u64(current_loc, a), get_stdout_stream());
            st_write_string(mv_string(" - "), get_stdout_stream());
            st_write_string(string_u64(instrs.len, a), get_stdout_stream());
            st_write_string(mv_string(")\n"), get_stdout_stream());

            for (size_t i = current_loc; i < instrs.len; i++) {
                int len = snprintf(NULL, 0, "%02x", instrs.data[i]) + 1;
                char* str = (char*)mem_alloc(sizeof(char) * len, a);
                snprintf(str, len, "%02" PRIx8, instrs.data[i]);
                Document* arg = mv_cstr_doc(str, a);

                push_ptr(arg, &nodes);
            }
             
            Document* doc = mv_hsep_doc(nodes, a);
            write_doc_formatted(doc, 120, get_formatted_stdout());
            st_write_string(mv_string("\n"), get_stdout_stream());
        }
        break;
    }

    default: {
        panic(mv_string("Invalid abstract term in polymorphic codegen."));
    }
    }

#ifdef DEBUG_ASSERT
    int64_t new_head = get_stack_head(env);
    int64_t diff = old_head - new_head;
    if (diff < 0) panic(mv_string("diff < 0!"));

    size_t stack_sz = is_variable_in(type, env) ?
        ADDRESS_SIZE : pi_stack_size_of(*type);

    // Justification for cast: stack size of is extremely unlikely to be 2^63 bytes
    //  in size!
    if (diff != (int64_t)stack_sz) {
        String expected = string_u64(stack_sz, a);
        String actual = string_i64(diff, a);
        String message = string_ncat(a, 4,
                                     mv_string("Address environment constraint violated: expected size of the stack is wrong!\nExpected "),
                                     expected, mv_string(" but got "), actual);
        panic(message);
    }
#endif
}

void generate_deferred_proc(ProcDefer deferred, AddressEnv* env, InternalContext ictx) {
#ifdef DEBUG_ASSERT
    int64_t old_head = get_stack_head(env);
#endif
    SynRef ref = deferred.proc;
    ErrorPoint* point = ictx.point;
    Allocator* a = ictx.a;
    Target target = ictx.target;
    InternalLinkData* links = ictx.links;
    Syntax syn = get_syntax(ref, ictx.tape);
    PiType* type = get_type(ref, ictx.tape);

    Assembler* ass = target.target;
    switch (syn.type) {
    case SProcedure: {
        uint8_t* caller_loc = get_instructions(deferred.backlink_from).data + deferred.backlink; 
        set_unaligned_ptr(caller_loc, get_instructions(target.code_aux).data + get_pos(target.code_aux));

        if (!deferred.in_poly_instance) {
            // We link differently for polymorphic instances
            target.target = deferred.backlink_from;
            backlink_code(target, deferred.backlink, links);
        }
        // Now, change the target and the assembler, such that code is now
        // generated in the 'code segment'. Then, generate the function body
        ass = target.code_aux;
        target.target = target.code_aux;
        ictx.target = target;

        // If in a polymorphic instance, add the parameters of that instance to
        // the function parameters (a closure will be made around this function)
        if (deferred.in_poly_instance) {
            InstanceArgs iargs = deferred.instance_args;
            SymPtrAMap implicits = mk_sym_ptr_amap(iargs.implicits->len + syn.procedure.implicits.len, a);
            AddrPiList implicit_types = mk_addr_list(iargs.implicits->len + syn.procedure.implicits.len, ictx.pia);
            PiType* old_type = get_type(ref, ictx.tape);
            PiType* new_type = mem_alloc(sizeof(PiType), a);
            *new_type = (PiType) {
                .sort = TProc,
                .proc.args = old_type->proc.args,
                .proc.implicits = implicit_types,
                .proc.ret = old_type->proc.ret,
            };
            PiType* all_type = mem_alloc(sizeof(PiType), a);
            SymAddrPiAMap vars = mk_sym_addr_piamap(iargs.implicits->len, ictx.pia);
            for (size_t i = 0; i < iargs.types->len; i++) {
                PiType* sort = mem_alloc(sizeof(PiType), a);
                sort->sort = TType;
                sym_addr_insert(iargs.types->data[i], sort, &vars);
            }
            *all_type = (PiType) {
                .sort = TAll,
                .binder.vars = vars,
                .binder.body = new_type,
            };
            instance_link_fn(get_pos(target.target), deferred.backlink, old_type, all_type, links, a);

            for (size_t i = 0; i < iargs.implicits->len; i++) {
                sym_ptr_insert(iargs.implicits->data[i].key, iargs.implicits->data[i].val, &implicits);
                push_addr(iargs.implicits->data[i].val, &implicit_types);
            }
            for (size_t i = 0; i < syn.procedure.implicits.len; i++) {
                sym_ptr_insert(syn.procedure.implicits.data[i].key, syn.procedure.implicits.data[i].val, &implicits);
                push_addr(syn.procedure.implicits.data[i].val, &implicit_types);
            }
            Syntax new_proc = {
                .type = SProcedure,
                .procedure.args = syn.procedure.args,
                .procedure.implicits = implicits,
                .procedure.body = syn.procedure.body,
                .procedure.preserve_dyn_memory = syn.procedure.preserve_dyn_memory,
                .procedure.is_recursive = syn.procedure.is_recursive,
                .procedure.recursive_sym = syn.procedure.recursive_sym,
            };
            SynRef new_ref = new_syntax(ictx.tape);
            set_syntax(new_ref, new_proc, ictx.tape);
            set_type(new_ref, new_type, ictx.tape);
            set_range(new_ref, get_range(ref, ictx.tape), ictx.tape);
            generate_polymorphic(*iargs.types, new_ref, env, ictx);
            // TODO: register the offset in current as a poly instance procedure offset.
            return;
        }


        RecBinding* rec = NULL; 
        RecBinding rbind; 
        if (syn.procedure.is_recursive) {
            rec = &rbind; 
            rbind = (RecBinding) {
                .sym = syn.procedure.recursive_sym,
                .offset = get_pos(ass),
            };
        }
        // Codegen function setup
        build_unary_op(Push, reg(VSTACK_HEAD, sz_64), ass, a, point);
        build_unary_op(Push, reg(DMEM_REGISTER, sz_64), ass, a, point);
        build_unary_op(Push, reg(RBP, sz_64), ass, a, point);
        build_binary_op(Mov, reg(RBP, sz_64), reg(RSP, sz_64), ass, a, point);

        // Codegen Procedure Body 
        size_t args_size = 0;
        SymSizeAssoc impl_sizes = mk_sym_size_assoc(syn.procedure.implicits.len, a);
        for (size_t i = 0; i < syn.procedure.implicits.len; i++) {
            size_t arg_size = pi_stack_size_of(*(PiType*)type->proc.implicits.data[i]);
            args_size += pi_stack_align(arg_size);
            sym_size_bind(syn.procedure.implicits.data[i].key , arg_size , &impl_sizes);
        }

        SymSizeAssoc arg_sizes = mk_sym_size_assoc(syn.procedure.args.len, a);
        for (size_t i = 0; i < syn.procedure.args.len; i++) {
            size_t arg_size = pi_stack_size_of(*(PiType*)type->proc.args.data[i]);
            args_size += arg_size;
            sym_size_bind(syn.procedure.args.data[i].key , arg_size , &arg_sizes);
        }

        address_start_proc(rec, impl_sizes, arg_sizes, env, a);
        generate_i(syn.procedure.body, env, ictx);
        address_end_proc(env, a);

        // Codegen function teardown:
        // + restore old RBP & VSTACK_HEAD in registers
        // + stash return address
        // + copy result down stack, accounting for
        //   + Return address, old RBP & old RSP
        //   + all arguments
        // + return to stashed address

        // Storage of function output 
        size_t ret_size = pi_stack_size_of(*get_type(syn.procedure.body, ictx.tape));

        // Note: R9, DMEM_REGISTER, VSTACK_HEAD, RBP were saved previously (in the prolog)
        //       RBX is for the return address, as it is non-volatile on SysV
        //       and Windows (important as stack_mode may call c code!)
        build_binary_op(Mov, reg(RBX, sz_64), rref8(RBP, 24, sz_64), ass, a, point);
        build_binary_op(Mov, reg(VSTACK_HEAD, sz_64), rref8(RBP, 16, sz_64), ass, a, point);
        if (!syn.procedure.preserve_dyn_memory) {
            build_binary_op(Mov, reg(DMEM_REGISTER, sz_64), rref8(RBP, 8, sz_64), ass, a, point);
        }
        build_binary_op(Mov, reg(RBP, sz_64), rref8(RBP, 0, sz_64), ass, a, point);

        generate_stack_move(args_size + 4 * ADDRESS_SIZE, 0, ret_size, ass, a, point);

        // Pop args
        build_binary_op(Add, reg(RSP, sz_64), imm32(args_size + 4 * ADDRESS_SIZE), ass, a, point);

        // push return address 
        build_unary_op(Push, reg(RBX, sz_64), ass, a, point);
        build_nullary_op(Ret, ass, a, point);
        break;
    }
    case SAll: {
        uint8_t* caller_loc = get_instructions(deferred.backlink_from).data + deferred.backlink; 
        set_unaligned_ptr(caller_loc, get_instructions(target.code_aux).data + get_pos(target.code_aux));

        if (!deferred.in_poly_instance) {
            // We link differently for polymorphic instances
            backlink_code(target, deferred.backlink, links);
        }
        // Now, change the target and the assembler, such that code is now
        // generated in the 'code segment'. Then, generate the function body
        ass = target.code_aux;
        target.target = target.code_aux;
        ictx.target = target;

        SymbolArray arr = mk_symbol_array(syn.all.args.len, ictx.a);
        for (size_t i = 0; i < syn.all.args.len; i++) {
            push_symbol(syn.all.args.data[i].key, &arr);
        }
        generate_polymorphic(arr, syn.all.body, env, ictx);
        break;
    }
    case SInstance: {
        panic(mv_string("TODO: implement me!"));
      /* From the perspective of a user, all instances are values where
       * (size-of i) == (size-of Address) for any instance i. From the
       * perspective of code-generation, however, there are two kinds of
       *  instances:
       *
       * Non-parametric instances
       * ------------------------
       *  These are the simpler variety: code-generation proceeds similarly to
       *  structures, except first some temporary space is allocated and then
       *  the instance is stored in that. If a module defines this instance, it
       *  simbly copies the memory into its own.
       *
       * Parametric instances
       * --------------------
       *  These are functions which take in a set of types and implicits,
       *  returning a new instance. Parametric instance functions are then
       *  instantiated by the type-checker at compile-time.
       * 
       *  In order to preserve the calling convention of instances, a lookup
       *  buffer/table is used, with the addresses of the relevant 'proc's in
       *  the code for the instance. Before an instance function is called,
       *  these addresses are replaced with wrappers which transparently pass
       *  through their arguments while instantiating the type/instance
       *  arguments for the instance, i.e. they form a sort of closure.
       * 
       *  Note: usage of local functions in this context won't work well? 
       *   How to fix local functinos...
       *   - Make them local state and therad through
       *   - 
       * OR Just monomorphize...
       */

        if (syn.instance.params.len > 0) {
            // 
            void* instance_address = get_instructions(target.code_aux).data;
            instance_address += get_instructions(target.code_aux).len;

            // Generate procedure value (push the address onto the stack)
            AsmResult out = build_binary_op(Mov, reg(RAX, sz_64), imm64((uint64_t)instance_address), ass, a, point);
            backlink_code(target, out.backlink, links);
            build_unary_op(Push, reg(RAX, sz_64), ass, a, point);
            data_stack_grow(env, ADDRESS_SIZE);

            // Now, change the target and the assembler, such that code is now
            // generated in the 'code segment'. Then, generate the function body
            ass = target.code_aux;
            target.target = target.code_aux;
            ictx.target = target;

            generate_polymorphic_instance(syn.instance.params, ref, env, ictx);
        } else {
            // TODO: account for if instances / implicits.len > 0

            size_t immediate_sz = 0;
            for (size_t i = 0; i < type->instance.fields.len; i++) {
                immediate_sz = pi_size_align(immediate_sz, pi_align_of(*(PiType*)type->instance.fields.data[i].val));
                immediate_sz += pi_size_of(*(PiType*)type->instance.fields.data[i].val);
            }
            build_binary_op(Mov, reg(RSI, sz_64), imm32(immediate_sz), ass, a, point);
            generate_tmp_malloc(reg(RAX, sz_64), reg(RSI, sz_64), ass, a, point);
            build_binary_op(Mov, reg(RCX, sz_64), reg(RAX, sz_64), ass, a, point);

            // Grow by address size to account for the fact that the for loop
            // keeps an address for the current field, which is updated each iteration.
            data_stack_grow(env, ADDRESS_SIZE);
            build_unary_op(Push, reg(RCX, sz_64), ass, a, point);

            // TODO (BUG): generate code that doesn't assume fields are in same order   

            // Alignment
            size_t index_offset = 0;
            for (size_t i = 0; i < type->instance.fields.len; i++) {
                // Generate field
                SynRef val = syn.instance.fields.data[i].val;
                generate_i(val, env, ictx);

                // The offset tells us how far up the stack we look to find the instance ptr
                size_t val_sz = pi_size_of(*get_type(val, ictx.tape));
                size_t val_stack_sz = pi_stack_align(val_sz);

                // Retrieve index (ptr) 
                // TODO (BUG): Check offset is < int8_t max.
                build_binary_op(Mov, reg(RCX, sz_64), rref8(RSP, pi_stack_align(val_stack_sz), sz_64), ass, a, point);

                // Align RCX
                size_t aligned_offset = pi_size_align(index_offset, pi_align_of(*get_type(val, ictx.tape)));
                if (index_offset != aligned_offset) {
                    size_t align = aligned_offset - index_offset;
                    build_binary_op(Add, reg(RCX, sz_64), imm32(align), ass, a, point);
                }

                // TODO (check if should replace with stack copy/move)
                generate_monomorphic_copy(RCX, RSP, val_sz, ass, a, point);

                // We need to increment the current field index to be able to access
                // the next
                build_binary_op(Add, reg(RCX, sz_64), imm32(val_sz), ass, a, point);
                index_offset += val_sz;

                // Pop value from stack
                build_binary_op(Add, reg(RSP, sz_64), imm32(pi_stack_align(val_stack_sz)), ass, a, point);
                data_stack_shrink(env, val_stack_sz);

                // Override index with new value
                build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(RCX, sz_64), ass, a, point);
            }

            build_binary_op(Mov, reg(RCX, sz_64), rref8(RSP, 0, sz_64), ass, a, point);
            build_binary_op(Sub, reg(RCX, sz_64), imm32(immediate_sz), ass, a, point);
            build_binary_op(Mov, rref8(RSP, 0, sz_64), reg(RCX, sz_64), ass, a, point);

            // Note: we don't shrink as the final address (on stack) is accounted
            // for by the 'grow' prior to the above for-loop
        }
        break;
    }

    default: {
        panic(mv_string("Invalid Argument to generate_deferred_proc"));
    }
    }

#ifdef DEBUG_ASSERT
    int64_t new_head = get_stack_head(env);
    int64_t diff = old_head - new_head;
    if (diff < 0) panic(mv_string("diff < 0!"));

    // This is for generating procedures, so stak should not be affected at the end
    if (diff != 0) {
        String actual = string_i64(diff, a);
        String message = string_ncat(a, 2,
                                     mv_string("Address environment constraint violated: expected size of the stack is wrong!\n"),
                                     mv_string("Expected 0, as is procedure generation but got "), 
                                     actual);
        panic(message);
    }
#endif
}


size_t calc_variant_stack_size(PtrArray* types) {
    size_t total = 0;
    for (size_t i = 0; i < types->len; i++) {
        total += pi_stack_size_of(*(PiType*)types->data[i]);
    }
    return total;
}

// Const_fold: evaluate and place 
void* const_fold(SynRef ref, AddressEnv *env, InternalContext ictx) {
    InternalLinkData* links = ictx.links;
    Target target = ictx.target;

    Allocator exalloc = mk_executable_allocator(ictx.a);

    // Catch error here; so can cleanup after self before further unwinding.
    ErrorPoint cleanup_point;
    if (catch_error(cleanup_point)) goto on_error;

    // As we will The 
    Target gen_target = {
        .target = mk_assembler(current_cpu_feature_flags(), &exalloc),
        .code_aux = ictx.target.code_aux,
        .data_aux = ictx.target.data_aux,
    };

    generate_i(ref, env, ictx);
    
    // The data chunk may be moved around during code-generation via 'realloc'
    // if it needs to grow. Thus, we backlink data here, to be safe.
    // TODO (INVESTIGATE BUG): check if also backlinking code makes sense?
    for (size_t i = 0; i < links->links.ed_links.len; i++) {
        LinkMetaData link = links->links.ed_links.data[i];
        void** address_ptr = (void**) ((void*)get_instructions(target.target).data + link.source_offset);
        *address_ptr= target.data_aux->data + link.dest_offset;
    }
    for (size_t i = 0; i < links->links.cd_links.len; i++) {
        LinkMetaData link = links->links.cd_links.data[i];
        void** address_ptr = (void**) ((void*)get_instructions(target.code_aux).data + link.source_offset);
        *address_ptr= target.data_aux->data + link.dest_offset;
    }
    for (size_t i = 0; i < links->links.dd_links.len; i++) {
        LinkMetaData link = links->links.dd_links.data[i];
        void** address_ptr = (void**) ((void*)target.data_aux->data + link.source_offset);
        *address_ptr= target.data_aux->data + link.dest_offset;
    }

    void* result = pico_run_expr(gen_target, pi_size_of(*get_type(ref, ictx.tape)), ictx.a, &cleanup_point);

    delete_assembler(gen_target.target);
    release_executable_allocator(exalloc);
    return result;

 on_error:
    delete_assembler(gen_target.target);
    release_executable_allocator(exalloc);
    throw_error(ictx.point, cleanup_point.error_message);
}

#endif
