(**************************************************************************)
(*  This file is part of BINSEC.                                          *)
(*                                                                        *)
(*  Copyright (C) 2016-2026                                               *)
(*    CEA (Commissariat à l'énergie atomique et aux énergies              *)
(*         alternatives)                                                  *)
(*                                                                        *)
(*  you can redistribute it and/or modify it under the terms of the GNU   *)
(*  Lesser General Public License as published by the Free Software       *)
(*  Foundation, version 2.1.                                              *)
(*                                                                        *)
(*  It is distributed in the hope that it will be useful,                 *)
(*  but WITHOUT ANY WARRANTY; without even the implied warranty of        *)
(*  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the         *)
(*  GNU Lesser General Public License for more details.                   *)
(*                                                                        *)
(*  See the GNU Lesser General Public License version 2.1                 *)
(*  for more details (enclosed in the file licenses/LGPLv2.1).            *)
(*                                                                        *)
(**************************************************************************)

open OUnit2
open Binsec_isa_riscv

(** asserts that the opcode [nibbles], at address 0x80000000, is lifted to the
    DBA block printed as [expected] *)
let eq_dba decode nibbles expected ctxt =
  let _, dhunk =
    decode (Reader.of_nibbles nibbles) (Virtual_address.create 0x80000000)
  in
  assert_equal ~ctxt ~printer:Fun.id expected
    (Format.asprintf "%a" Dhunk.pp dhunk)

let tests =
  [
    "c.lw a5,124(a0) (RV32)"
    >:: eq_dba Riscv_to_dba.decode_32 "7c5d"
          " 0: a5<32> := @[(a0<32> + 124<32>),<-,4];\n\
          \ 1: goto (0x80000002, 0) \n";
    "c.ld a5,248(a0) (RV64)"
    >:: eq_dba Riscv_to_dba.decode_64 "7c7d"
          " 0: a5<64> := @[(a0<64> + 248<64>),<-,8];\n\
          \ 1: goto (0x80000002, 0) \n";
  ]

(* run the tests *)
let () = run_test_tt_main ("RISC-V" >::: tests)
