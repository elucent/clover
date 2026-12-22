#ifndef JASMINE_PASS_REPR_H
#define JASMINE_PASS_REPR_H

#include "jasmine/pass.h"
#include "jasmine/type.h"
#include "jasmine/pass/target.h"

namespace jasmine {
    template<typename Target>
    i32 TargetSpecificPasses<Target>::offset(Function& fn, TypeIndex aggregate, i32 field) const {
        assert(isStruct(fn.typeContext(), aggregate));
        assert(aggregate >= 0 && (u32)aggregate < structFieldIndices.size());
        return fieldOffsets[structFieldIndices[aggregate] + field];
    }

    template<typename Target>
    void collectFields(const TargetSpecificPasses<Target>* passes, Function& fn, TypeIndex type, vec<Repr>& reprs) {
        if (isCompound(type)) {
            const auto& compound = fn.typeContext()[type];
            switch (compound.kind()) {
                case CompoundType::FUNCTION:
                    reprs.push(passes->repr(PTR));
                    break;
                case CompoundType::ARRAY: {
                    Repr repr = passes->repr(compound.elementType());
                    if (max(repr.size(), repr.alignment()) * compound.length() > 64)
                        reprs.push(Repr::Memory(repr.alignment(), compound.length() * repr.size()));
                    else for (u32 i = 0; i < compound.length(); i ++)
                        collectFields(passes, fn, compound.elementType(), reprs);
                    break;
                }
                case CompoundType::STRUCT: {
                    u32 size = 0;
                    u32 nReprs = reprs.size();
                    for (auto [i, field] : enumerate(compound.fields())) {
                        auto repr = passes->repr(field);
                        while (size % repr.alignment())
                           size ++;
                        size += repr.size();
                        if (size > 64) {
                            reprs.trim(reprs.size() - nReprs);
                            reprs.push(passes->repr(type));
                            break;
                        }
                        collectFields(passes, fn, field, reprs);
                    }
                    break;
                }
                case CompoundType::UNION: {
                    Repr r = passes->repr(type);
                    u32 size = r.size();
                    if (size > 64)
                        reprs.push(r);
                    else {
                        u32 align = r.alignment();
                        for (u32 i = 0; i < size; i += align) {
                            switch (align) {
                                case 1: reprs.push(Repr::Scalar(Size::BITS8)); break;
                                case 2: reprs.push(Repr::Scalar(Size::BITS16)); break;
                                case 4: reprs.push(Repr::Scalar(Size::BITS32)); break;
                                case 8: reprs.push(Repr::Scalar(Size::BITS64)); break;
                                default:
                                    unreachable("Unexpected alignment for union type: ", align);
                            }
                        }
                    }
                    break;
                }
                case CompoundType::VECTOR:
                    unreachable("TODO: Handle passing vector types.");
                default:
                    unreachable("Unexpected compound type in parameter passing.");
            }
        } else
            reprs.push(passes->repr(type));
    }

    template<typename Target>
    MaybePair<ASMVal> TargetSpecificPasses<Target>::placeParameter(Function& fn, TypeIndex type, void* state) const {
        if (isCompound(type)) {
            vec<Repr> reprs;
            collectFields(this, fn, type, reprs);
            return Target::place_aggregate_parameter(state, reprs);
        } else
            return Target::place_scalar_parameter(state, this->repr(type));
    }

    template<typename Target>
    MaybePair<ASMVal> TargetSpecificPasses<Target>::placeReturnValue(Function& fn, TypeIndex type, void* state) const {
        assert(type != VOID);
        if (isFunction(fn.typeContext(), type))
            type = PTR; // Functions are passed as pointers.
        if (isCompound(type)) {
            vec<Repr> reprs;
            collectFields(this, fn, type, reprs);
            return Target::place_aggregate_return_value(state, reprs);
        } else {
            Repr repr = this->repr(type);
            return Target::place_scalar_return_value(state, this->repr(type));
        }
    }

    inline Operand operandFromPlacement(Function& fn, MaybePair<ASMVal> placement) {
        if (placement.isPair())
            return fn.regPair(placement.first.reg, placement.second.reg);
        else {
            ASMVal singular = placement.first;
            if (singular.is_reg()) return fn.reg(singular.reg);
            else if (singular.kind == ASMVal::MEM) {
                assert(singular.memkind == ASMVal::REG_OFFSET);
                return fn.memory(singular.base, singular.offset);
            }
        }
        unreachable("Can't convert placement to operand");
    }

    template<typename Target>
    void TargetSpecificPasses<Target>::placeCall(Function& fn, TypeIndex type, CachedCall& call) const {
        void* state = Target::start_placing_parameters();
        const auto& fntype = fn.typeContext()[type];
        call.returnValue = operandFromPlacement(fn, placeReturnValue(fn, fntype.returnType(), state));
        for (u32 i = 0; i < fntype.argumentCount; i ++) {
            auto t = fntype.arguments()[i];
            auto placement = placeParameter(fn, t, state);
            call.parameters.push(operandFromPlacement(fn, placement));
        }
        Target::finish_placing_parameters(state);
    }

    template<typename Target>
    Repr TargetSpecificPasses<Target>::repr(TypeIndex type) const {
        if (type < 0) {
            static const Repr reprs[16] = {
                Repr::Scalar(Size::BITS8), // I8
                Repr::Scalar(Size::BITS16), // I16
                Repr::Scalar(Size::BITS32), // I32
                Repr::Scalar(Size::BITS64), // I64
                Repr::Scalar(Size::BITS8), // U8
                Repr::Scalar(Size::BITS16), // U16
                Repr::Scalar(Size::BITS32), // U32
                Repr::Scalar(Size::BITS64), // U64
                Repr::Scalar(Target::ptr_size()), // PTR
                Repr::Scalar(Target::ptr_size()), // REF
                Repr::Scalar(Size::FLOAT32), // F32
                Repr::Scalar(Size::FLOAT64), // F64
                Repr::Scalar(Target::ptr_size()), // VOID
                Repr::Scalar(Target::ptr_size()), // UNDEFINED
                Repr::Scalar(Size::BITS8), // BOOL
                Repr::Scalar(Target::ptr_size()), // INVALID
            };
            assert(~type < 16);
            return reprs[~type];
        }

        assert(type >= 0 && type < reprs.size());
        return reprs[type];
    }

    template<typename Target>
    struct MemoryMover {
        TargetSpecificPassInterface* passes;
        Block block;
        Repr repr;
        Operand dstOperand, srcOperand;
        u32 dstOffset, srcOffset;
        u32 dstAlign, srcAlign;
        bool hasDst, hasSrc;

        inline MemoryMover(TargetSpecificPassInterface* passes_in, Block block_in, Repr repr_in):
            passes(passes_in), block(block_in), repr(repr_in), dstOffset(0), srcOffset(0),
            dstAlign(0), srcAlign(0), hasDst(false), hasSrc(false) {}

        inline MemoryMover& dst(Operand operand) {
            if (operand.kind == Operand::Memory && (operand.base == Target::fp || operand.base == Target::sp))
                dstAlign = operand.offset == 0 ? 16 : 1 << ctz32(operand.offset);
            dstOperand = operand;
            hasDst = true;
            return *this;
        }

        inline MemoryMover& src(Operand operand) {
            if (operand.kind == Operand::Memory && (operand.base == Target::fp || operand.base == Target::sp))
                srcAlign = operand.offset == 0 ? 16 : 1u << ctz32(operand.offset);
            srcOperand = operand;
            hasSrc = true;
            return *this;
        }

        inline void moveWithOffset(TypeIndex type, Operand dst, Operand src, Operand scratch, u32 dstOffset, u32 srcOffset) {
            assert(src.kind == Operand::Memory && dst.kind == Operand::Memory);
            block.addNode(Opcode::LOAD, type, scratch, block.function->memory(src.base, src.offset + srcOffset));
            block.addNode(Opcode::STORE, type, block.function->memory(dst.base, dst.offset + dstOffset), scratch);
        }

        template<TypeIndex T, u32 N>
        inline void moveWithSize(Operand dstOperand, Operand srcOperand, Operand scratch, u32 size, u32 dstOffset, u32 srcOffset) {
            u32 i = 0;
            for (; i <= size - N; i += N)
                moveWithOffset(T, dstOperand, srcOperand, scratch, dstOffset + i, srcOffset + i);
            if (i != size)
                moveWithOffset(T, dstOperand, srcOperand, scratch, dstOffset + size - N, srcOffset + size - N);
        }

        inline Block generate(Operand scratch) {
            assert(hasDst && hasSrc);
            assert(scratch.isReg());
            assert(scratch.reg != dstOperand.base);
            assert(scratch.reg != srcOperand.base);
            u32 size = repr.size();
            u32 i = 0;

            // Assume we don't care about alignment for now.
            if (size >= 8)
                moveWithSize<I64, 8>(dstOperand, srcOperand, scratch, size, dstOffset, srcOffset);
            else if (size >= 4)
                moveWithSize<I32, 4>(dstOperand, srcOperand, scratch, size, dstOffset, srcOffset);
            else {
                if (size >= 2) {
                    moveWithOffset(I16, dstOperand, srcOperand, scratch, dstOffset, srcOffset);
                    dstOffset += 2;
                    srcOffset += 2;
                    size -= 2;
                }
                if (size)
                    moveWithOffset(I8, dstOperand, srcOperand, scratch, dstOffset, srcOffset);
            }

            // u32 align = max(repr.alignment(), min(dstAlign, srcAlign));
            // if (align >= 8) for (; i < size / 8; i ++)
            //     moveWithOffset(I64, dstOperand, srcOperand, scratch, dstOffset + i * 8, srcOffset + i * 8);
            // i *= 2;
            // if (align >= 4) for (; i < size / 4; i ++)
            //     moveWithOffset(I32, dstOperand, srcOperand, scratch, dstOffset + i * 4, srcOffset + i * 4);
            // i *= 2;
            // if (align >= 2) for (; i < size / 2; i ++)
            //     moveWithOffset(I16, dstOperand, srcOperand, scratch, dstOffset + i * 2, srcOffset + i * 2);
            // i *= 2;
            // for (; i < size; i ++)
            //     moveWithOffset(I8, dstOperand, srcOperand, scratch, dstOffset + i, srcOffset + i);
            return block;
        }
    };

    template<typename Target>
    void TargetSpecificPasses<Target>::lowerTypes(Module* module) {
        TypeContext& typeCtx = typeContext(module);
        for (u32 i = reprs.size(); i < typeCtx.types.size(); i ++) {
            const CompoundType& compound = typeCtx[i];
            Repr repr;
            switch (compound.kind()) {
                case CompoundType::VECTOR:
                    repr = Repr::Vector(this->repr(compound.elementType()).scalar.size, compound.length());
                    break;
                case CompoundType::FUNCTION:
                    repr = Repr::Scalar(Target::ptr_size());
                    break;
                case CompoundType::ARRAY:
                    repr = Repr::Memory(this->repr(compound.elementType()).alignment(), this->repr(compound.elementType()).size() * compound.length());
                    break;
                case CompoundType::UNION: {
                    u8 align = 1;
                    u32 size = 0;
                    for (auto t : compound.cases()) {
                        Repr r = this->repr(t);
                        align = max<u8>(r.alignment(), align);
                        size = max<u32>(r.size(), size);
                    }
                    while (size % align) ++ size;
                    repr = Repr::Memory(align, size);
                    break;
                }
                case CompoundType::STRUCT: {
                    u8 align = 1;
                    u32 size = 0;
                    structFieldIndices.push(fieldOffsets.size()); // Not a struct, has no struct field indices.
                    for (auto t : compound.fields()) {
                        Repr r = this->repr(t);
                        align = max<u8>(r.alignment(), align);
                        while (size % r.alignment()) ++ size;
                        fieldOffsets.push(size);
                        size += r.size();
                    }
                    while (size % align) ++ size;
                    repr = Repr::Memory(align, size);
                    break;
                }
            }
            assert(i == reprs.size());
            reprs.push(repr);
            if (compound.kind() != CompoundType::STRUCT)
                structFieldIndices.push(-1); // Not a struct, has no struct field indices.
        }
    }

    template<typename T>
    inline Scratches scratchAndClobberNode(PassContext& ctx, Function& fn, Node node, RegSet& clobbers);

    inline Scratches defaultScratchesForNode(PassContext& ctx, Function& fn, Node node) {
        auto constCount = [&]() -> u32 {
            u32 sum = 0;
            for (Operand operand : node.uses()) {
                if (operand.isConst())
                    sum ++;
            }
            return sum;
        };
        switch (node.opcode()) {
            case Opcode::ADD:
            case Opcode::SUB:
            case Opcode::MUL:
            case Opcode::DIV:
            case Opcode::REM:
                if (isFloat(node.type()))
                    return { 0, max<u8>(1, 2 - constCount()) };
                return { max<u8>(1, 2 - constCount()), 0 };
            case Opcode::MIN:
            case Opcode::MAX:
                return { 0, max<u8>(1, 2 - constCount()) };
            case Opcode::IS_LT:
            case Opcode::IS_LE:
            case Opcode::IS_GT:
            case Opcode::IS_GE:
            case Opcode::IS_EQ:
            case Opcode::IS_NE:
                if (isFloat(node.type()))
                    return { 1, u8(2 - constCount()) };
                return { max<u8>(1, 2 - constCount()), 0 };
            case Opcode::AND:
            case Opcode::OR:
            case Opcode::XOR:
            case Opcode::SHL:
            case Opcode::SHR:
            case Opcode::ROL:
            case Opcode::ROR: // Binary operators.
                return { max<u8>(1, 2 - constCount()), 0 };
            case Opcode::BR_LT:
            case Opcode::BR_LE:
            case Opcode::BR_GT:
            case Opcode::BR_GE:
            case Opcode::BR_EQ:
            case Opcode::BR_NE: // Branches have no output, so they can get away with none.
                if (isFloat(node.type()))
                    return { 0, u8(2 - constCount()) };
                return { u8(2 - constCount()), 0 };
            case Opcode::BR_INB:
            case Opcode::BR_OOB:
                if (isFloat(node.type()))
                    return { 0, u8(3 - constCount()) };
                return { u8(3 - constCount()), 0 };
            case Opcode::NEG:
            case Opcode::MOV:
                if (isFloat(node.type()))
                    return { 0, 1 };
                return { 1, 0 };
            case Opcode::ABS:
            case Opcode::FLOOR:
            case Opcode::CEIL:
            case Opcode::ROUND:
                return { 0, 1 };
            case Opcode::NOT:
            case Opcode::LZCNT:
            case Opcode::TZCNT:
            case Opcode::POPCNT:
            case Opcode::ALLOCA:
            case Opcode::BR_IF:
            case Opcode::BR_IF_NOT:
                return { 1, 0 };
            case Opcode::BR_TABLE:
                return { 2, 0 };
            case Opcode::CONVERT:
            case Opcode::BITCAST:
                return {
                    u8(!isFloat(node.type()) || !isFloat(node.operand(1).type) ? 1 : 0),
                    u8(isFloat(node.type()) || isFloat(node.operand(1).type) ? 1 : 0)
                };
            case Opcode::ADDR:
            case Opcode::ADDR_FIELD:
            case Opcode::ADDR_INDEX:
            case Opcode::OFFSET_FIELD:
                return { 1, 0 };
            case Opcode::OFFSET_INDEX:
                return { 2, 0 };
            case Opcode::GET_INDEX:
            case Opcode::SET_INDEX:
                if (isFloat(node.type()))
                    return { 2, 1 };
                return { 2, 0 }; // One for the index/address, one to execute memory/memory moves.
            case Opcode::LOAD:
            case Opcode::STORE:
                if (isFloat(node.type()))
                    return { 1, 1 };
                return { 2, 0 };
            case Opcode::GET_FIELD:
            case Opcode::SET_FIELD:
            case Opcode::LOAD_FIELD:
            case Opcode::STORE_FIELD: {
                TypeIndex fieldType = fn.typeContext()[node.type()].fields()[fn.intValueOf(node.operand(node.opcode() == Opcode::SET_FIELD || node.opcode() == Opcode::STORE_FIELD ? 1 : 2))];
                bool isPointer = node.opcode() == Opcode::LOAD_FIELD || node.opcode() == Opcode::STORE_FIELD;
                bool isMemory = !isFloat(fieldType) && !isGPType(fn, fieldType);
                if (isFloat(fieldType))
                    return { isPointer, 1 };
                return { u8(1 + isPointer), 0 };
            }
            case Opcode::LOAD_INDEX:
            case Opcode::STORE_INDEX:
                if (isFloat(node.type()))
                    return { 3, 1 };
                return { 3, 0 };
            case Opcode::CALL:
            case Opcode::CALL_VOID:
                return { 0, 0 }; // We dynamically select a scratch during lowering based on the arguments.
            case Opcode::RET:
                return { 1, 0 }; // If we need to do a memory/memory return.
            case Opcode::NOP:
            case Opcode::BR:
            case Opcode::PUSH:
            case Opcode::POP:
            case Opcode::VAR:
            case Opcode::TRAP:
            case Opcode::COMMENT:
                return { 0, 0 };
            default:
                unreachable("Unspecified clobbers for node with opcode ", OPCODE_NAMES[(u32)node.opcode()]);
        }
    }

    template<>
    inline Scratches scratchAndClobberNode<AMD64Assembler>(PassContext& ctx, Function& fn, Node node, RegSet& clobbers) {
        Scratches scratches = defaultScratchesForNode(ctx, fn, node);
        switch (node.opcode()) {
            case Opcode::DIV:
            case Opcode::REM:
                if (isInt(node.type())) {
                    clobbers.add(AMD64Assembler::RAX);
                    clobbers.add(AMD64Assembler::RDX);
                    if (node.type() != U8 && node.type() != I8)
                        clobbers.add(AMD64Assembler::RCX);
                } else if (isFloat(node.type()))
                    clobbers.add(AMD64Assembler::XMM0);
                break;
            case Opcode::SHL:
            case Opcode::SHR:
            case Opcode::ROL:
            case Opcode::ROR:
                clobbers.add(AMD64Assembler::RCX);
                break;
            case Opcode::IS_LT:
            case Opcode::IS_LE:
            case Opcode::IS_GT:
            case Opcode::IS_GE:
            case Opcode::IS_EQ:
            case Opcode::IS_NE:
            case Opcode::BR_LT:
            case Opcode::BR_LE:
            case Opcode::BR_GT:
            case Opcode::BR_GE:
            case Opcode::BR_EQ:
            case Opcode::BR_NE:
                if (isFloat(node.type()))
                    clobbers.add(AMD64Assembler::XMM0);
                break;
            default:
                break;
        }
        return scratches;
    }

    template<>
    inline Scratches scratchAndClobberNode<AMD64LinuxAssembler>(PassContext& ctx, Function& fn, Node node, RegSet& clobbers) {
        return scratchAndClobberNode<AMD64Assembler>(ctx, fn, node, clobbers);
    }

    template<typename T>
    inline Scratches scratchAndClobberNode(PassContext& ctx, Function& fn, Node node, RegSet& clobbers) {
        return scratchAndClobberNode<typename T::Underlying>(ctx, fn, node, clobbers);
    }

    template<typename Target>
    inline void checkForCalls(PassContext& ctx, TargetSpecificPasses<Target>& targetCtx, Function& fn, Node node, PassContext::CallList& calls, PassContext::CallSites& sites) {
        if UNLIKELY(isCall(node.opcode())) {
            assert(calls.size() == node.index());
            calls.push(sites.size());
            sites.push(CallSite());
            sites.back().node = node.index();
            auto& compound = fn.typeContext()[node.type()];

            void* state = Target::start_placing_parameters();
            if (node.opcode() == Opcode::CALL) {
                auto placement = targetCtx.placeReturnValue(fn, compound.returnType(), state);
                sites.back().returnValue = operandFromPlacement(fn, placement);
            } else
                sites.back().returnValue = fn.invalid();

            for (auto [i, t] : enumerate(compound.arguments())) {
                auto placement = targetCtx.placeParameter(fn, t, state);
                Operand result = operandFromPlacement(fn, placement);
                sites.back().parameters.push(result);
            }
            Target::finish_placing_parameters(state);
        } else
            calls.push(-1);
    }

    template<typename Target>
    void TargetSpecificPasses<Target>::computeClobbers(PassContext& ctx, Function& fn) {
        ctx.did(CLOBBERS);
        auto& callList = *ctx.callInsns;
        auto& callSites = *ctx.callSites;
        auto& clobberList = *ctx.clobberList;
        auto& scratchesPerNode = *ctx.scratchesPerNode;
        for (u32 i = 0; i < fn.nodeList.size(); i ++) {
            checkForCalls(ctx, *this, fn, fn.node(i), callList, callSites);
            RegSet clobbers;
            Scratches scratchesNeeded = scratchAndClobberNode<Target>(ctx, fn, fn.node(i), clobbers);
            clobberList.push(clobbers);
            scratchesPerNode.push(scratchesNeeded);
        }
    }

    inline bool isTrivialEdge(Edge edge) {
        return edge.moves().size() == 0;
    };

    inline void breakCriticalEdges(Function& fn, vec<BlockIndex>& oldToNewMapping, vec<BlockIndex>& newToFinalMapping, vec<i32>& moveBlocks) {
        for (BlockIndex b : indices(fn.blockList))
            moveBlocks.push(-1), newToFinalMapping.push(-1), oldToNewMapping.push(-1);

        u32 initialBlockCount = fn.blockList.size();
        i32 finalIndex = 0;
        for (BlockIndex b : indices(fn.blockList)) {
            Block block = fn.addBlock();
            oldToNewMapping[b] = block.index();
            newToFinalMapping.push(finalIndex ++);
            for (const auto& e : fn.block(b).predecessors())
                block.addPredecessor(e);

            int nonTrivialEdges = 0;
            bool isSwitch = fn.block(b).last().opcode() == Opcode::BR_TABLE;
            for (auto e : fn.block(b).successors()) {
                block.addSuccessor(e);
                if (!isTrivialEdge(e) && isSwitch) {
                    auto moveBlock = fn.addBlock();
                    auto succ = e.dest();
                    e.setDest(moveBlock);
                    moveBlock.addSuccessor(fn.addEdge(moveBlock, succ));
                    newToFinalMapping.push(finalIndex ++);
                } else if (!isTrivialEdge(e))
                    nonTrivialEdges ++;
                if (nonTrivialEdges > 1) {
                    moveBlocks[b] = fn.addBlock().index();
                    newToFinalMapping.push(finalIndex ++);
                }
            }
        }

        for (Edge e : fn.edges()) {
            e.header().src = oldToNewMapping[e.header().src];
            e.header().dest = oldToNewMapping[e.header().dest];
        }
    }

    inline void removeOldBlocks(Function& fn, const vec<BlockIndex>& newToFinalMapping) {
        i32 finalBlockCount = 0;
        for (auto [i, b] : enumerate(newToFinalMapping)) {
            if (b == -1) continue;
            fn.blockList[b] = fn.blockList[i];
            finalBlockCount ++;
        }
        for (auto e : fn.edges()) {
            i32 fin = newToFinalMapping[e.srcIndex()];
            if (fin == -1) continue;
            e.header().src = newToFinalMapping[e.header().src];
            e.header().dest = newToFinalMapping[e.header().dest];
            e.clearMoves();
        }
        while (fn.blockList.size() > finalBlockCount)
            fn.blockList.pop();
    }
}

#endif