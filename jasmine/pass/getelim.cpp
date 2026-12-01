#ifndef JASMINE_PASS_GET_SET_ELIMINATION_H
#define JASMINE_PASS_GET_SET_ELIMINATION_H

#include "jasmine/pass.h"

namespace jasmine {
    void eliminateGetAndSet(PassContext& ctx, Function& fn) {
        for (Block block : fn.blocks()) for (Node node : block.nodes()) switch (node.opcode()) {
            case Opcode::LOAD:
            case Opcode::LOAD_INDEX:
                if (node.operand(1).isReg())
                    node.operand(1) = fn.memory(node.operand(1).reg, 0);
                break;
            case Opcode::STORE:
            case Opcode::STORE_INDEX:
                if (node.operand(0).isReg())
                    node.operand(0) = fn.memory(node.operand(0).reg, 0);
                break;
            case Opcode::LOAD_FIELD: {
                assert(node.operand(1).isReg());
                auto fieldId = fn.intValueOf(node.operand(2));
                auto offset = ctx.targetSpecificPasses->offset(fn, node.type(), fieldId);
                node.operand(1) = fn.memory(node.operand(1).reg, offset);
                node.setType(fn.typeContext()[node.type()].fields()[fieldId]);
                node.setOpcode(Opcode::LOAD);
                node.setArity(2);
                break;
            }
            case Opcode::STORE_FIELD: {
                assert(node.operand(0).isReg());
                auto fieldId = fn.intValueOf(node.operand(1));
                auto offset = ctx.targetSpecificPasses->offset(fn, node.type(), fieldId);
                node.operand(0) = fn.memory(node.operand(0).reg, offset);
                node.setType(fn.typeContext()[node.type()].fields()[fieldId]);
                node.setOpcode(Opcode::STORE);
                node.operand(1) = node.operand(2);
                node.setArity(2);
                break;
            }
            case Opcode::GET_FIELD: {
                assert(node.operand(1).kind == Operand::Memory);
                auto fieldId = fn.intValueOf(node.operand(2));
                auto offset = ctx.targetSpecificPasses->offset(fn, node.type(), fieldId);
                node.operand(1).offset += offset;
                node.setOpcode(Opcode::LOAD);
                node.setType(fn.typeContext()[node.type()].fields()[fieldId]);
                node.setArity(2);
                break;
            }
            case Opcode::GET_INDEX:
                assert(node.operand(1).kind == Operand::Memory);
                node.setOpcode(Opcode::LOAD_INDEX);
                break;
            case Opcode::SET_FIELD: {
                assert(node.operand(0).kind == Operand::Memory);
                auto fieldId = fn.intValueOf(node.operand(1));
                auto offset = ctx.targetSpecificPasses->offset(fn, node.type(), fieldId);
                node.operand(0).offset += offset;
                node.setOpcode(Opcode::STORE);
                node.operand(1) = node.operand(2);
                node.setType(fn.typeContext()[node.type()].fields()[fieldId]);
                node.setArity(2);
                break;
            }
            case Opcode::SET_INDEX:
                assert(node.operand(0).kind == Operand::Memory);
                node.setOpcode(Opcode::STORE_INDEX);
                break;
            case Opcode::ADDR_FIELD: {
                assert(node.operand(1).kind == Operand::Memory);
                auto fieldId = fn.intValueOf(node.operand(2));
                auto offset = ctx.targetSpecificPasses->offset(fn, node.type(), fieldId);
                node.setOpcode(Opcode::ADDR);
                node.operand(1).offset += offset;
                node.setType(PTR);
                node.setArity(2);
                break;
            }
            case Opcode::PACK_FIELDS: {
                const_slice<Operand> fields = node.operands().drop(3);
                const auto& aggregate = fn.typeContext()[node.operand(1).type];
                if (aggregate.kind() == CompoundType::STRUCT) {
                    //
                } else {
                    //
                }
                break;
            }
            case Opcode::UNPACK_FIELDS: {

            }
            default:
                break;
        }
    }
}

#endif