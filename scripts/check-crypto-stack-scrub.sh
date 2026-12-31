#!/usr/bin/env sh
set -eu
# Analyze the actual reclaim interval and caller frames, then instrument a
# compiled fixture. Marker writes use retired stack below the imminent scrub;
# caller-frame scans check every scrub caller's own live frame [0(%rsp) .. frame).
# A mutant replaces one phase's call with no wipe or a 64-byte wipe, or plants
# a real secret word in the scrub caller's own frame; all assertions stay identical.
{ [ "$#" -eq 5 ] || [ "$#" -eq 6 ]; } || { echo 'usage: check-crypto-stack-scrub.sh ASSEMBLY OUTPUT TARGET OPT MUTANT [production|injected]' >&2; exit 2; }
assembly=$1
output=$2
target=$3
opt=$4
mutant=$5
case ${6:-production} in
    production) phases=15 ;;
    injected) phases=17 ;;
    *) echo 'invalid residue probe build' >&2; exit 2 ;;
esac
mkdir -p "$output"
LC_ALL=C awk -v output="$output" -v target="$target" -v opt="$opt" -v mutant="$mutant" -v phases="$phases" '
function fail(message) { print "crypto-stack-scrub: " message > "/dev/stderr"; failed=1; exit 1 }
function trim(s) { sub(/^[[:space:]]+/, "", s); sub(/[[:space:]]+$/, "", s); return s }
# Restrict proof operands to decimal as emitted by the compiler. A leading zero
# can denote octal in assembly, and AWK silently coerces malformed operands.
function decimal(s) {
    if (s !~ /^(0|[1-9][0-9]*)$/ || s+0>2147483647) return -1
    return s+0
}
function immediate(s) {
    sub(/^[^$]*[$]/, "", s)
    sub(/, %[a-z0-9]+$/, "", s)
    return decimal(s)
}
function selected(n) {
    return n ~ /^_tl_stdlib_crypto_/ || n ~ /^_tl_(__tl_lambda_)+stdlib_crypto_/ ||
           n ~ /^\.L_tl_fn_entry_(__tl_lambda_)+stdlib_slashcrypto_/ ||
           n ~ /^(scrub_|aes_audit_|gcm_audit_)/ || n == "main" || has_scrub[n]
}
function reclaim(n) { return n ~ /^_tl_stdlib_crypto_stack_scrub_/ }
function gp(r) { return r ~ /^%r(ax|bx|cx|dx|si|di|bp|[89]|1[0-5])$/ }
# Under TypeLisp Internal ABI on both Linux and Windows, %rsi and %rdi are
# caller-saved; only %rbx, %rbp, and %r12-%r15 are universally callee-saved.
function is_callee_saved(r) {
    return r ~ /^%r(bx|bp|1[2-5])$/
}
function qword_reg(r) {
    if (r ~ /^%e(ax|bx|cx|dx|si|di|bp)$/) return "%r" substr(r,3)
    if (r ~ /^%r([89]|1[0-5])d$/) return substr(r,1,length(r)-1)
    return ""
}
function norm_gp64(r) {
    if (gp(r)) return r
    if (r ~ /^%e(ax|bx|cx|dx|si|di|bp)$/) return "%r" substr(r,3)
    if (r ~ /^%r([89]|1[0-5])[dwb]$/) { sub(/[dwb]$/, "", r); return r }
    if (r ~ /^%([abcd]x|[sd]i|bp)$/) return "%r" substr(r,2)
    if (r ~ /^%([abcd][lh]|[sd]il|bpl)$/) {
        if (r ~ /^%a/) return "%rax"
        if (r ~ /^%bpl$/) return "%rbp"
        if (r ~ /^%b/) return "%rbx"
        if (r ~ /^%c/) return "%rcx"
        if (r ~ /^%d[lh]$/) return "%rdx"
        if (r ~ /^%dil$/) return "%rdi"
        if (r ~ /^%sil$/) return "%rsi"
    }
    return ""
}
function split_ops(rest, out_ops,  i,len,depth,ch,cur,n) {
    delete out_ops
    len=length(rest)
    if (len==0) return 0
    n=0; depth=0; cur=""
    for (i=1;i<=len;i++) {
        ch=substr(rest,i,1)
        if (ch=="(") { depth++; cur=cur ch }
        else if (ch==")") { if (depth>0) depth--; cur=cur ch }
        else if (depth==0 && ch==",") {
            out_ops[++n]=trim(cur); cur=""
        } else cur=cur ch
    }
    out_ops[++n]=trim(cur)
    return n
}
function displacement(operand, offset) {
    offset=operand; sub(/\(%[a-z0-9]+\)$/, "", offset)
    return (offset=="" ? 0 : decimal(offset))
}
function valid_slot(offset, size) { return offset>=0 && offset%8==0 && offset+8<=size }
function known_chkstk(  code,steps,i,num,line) {
    line=label["__chkstk"]
    if (!line) return 0
    # Match the runtime probe, including the return address and two saved registers.
    code="pushq %rcx;pushq %rax;movq %rax, %rcx;leaq 24(%rsp), %rax;"
    code=code ".L_tl_ck_loop:;cmpq $4096, %rcx;jb .L_tl_ck_done;subq $4096, %rax;"
    code=code "movb $0, (%rax);subq $4096, %rcx;jmp .L_tl_ck_loop;.L_tl_ck_done:;"
    code=code "subq %rcx, %rax;movb $0, (%rax);popq %rax;popq %rcx;ret"
    num=split(code,steps,";")
    for (i=1;i<=num;i++) if (trim(source[line+i])!=steps[i]) return 0
    return 1
}
function wipe_arg(symbol, wipe,  line,move) {
    if (symbol==wipe) return (target ~ /windows/ ? "%rcx" : "%rdi")
    # The Linux group entry can marshal the pointer into RDI then fall through.
    line=label[symbol]
    if (target ~ /windows/ || symbol !~ /^"__tl_arg_entry:[0-9]+"$/ || !line ||
        trim(source[line+2])!=".size " symbol ", . - " symbol ||
        trim(source[line+3])!=wipe ":") return ""
    if (split(trim(source[line+1]),move,/[ ,]+/)!=3 || move[1]!="movq" ||
        !gp(move[2]) || move[3]!="%rdi") return ""
    return move[2]
}
# Validate a lowered Win64 UNWIND_INFO byte sequence: allow only
# UWOP_PUSH_NONVOL (0) strictly before UWOP_ALLOC_LARGE (1) / UWOP_ALLOC_SMALL (2)
# ending at SizeOfProlog, with FrameReg/FrameOffset == 0 (no setframe/savexmm/savereg).
function xdata_is_safe(xname,  nbytes,prolog,codes,frame_reg,idx,code_off,info_op,op,info,alloc_off) {
    nbytes=xdata_len[xname]+0
    if (nbytes<4) return 0
    prolog=xdata_byte[xname,2]+0
    codes=xdata_byte[xname,3]+0
    frame_reg=xdata_byte[xname,4]+0
    if (frame_reg!=0) return 0
    if (4+2*codes>nbytes) return 0
    alloc_off=-1
    idx=0
    while (idx<codes) {
        code_off=xdata_byte[xname,5+2*idx]+0
        info_op=xdata_byte[xname,6+2*idx]+0
        op=info_op%16
        info=int(info_op/16)
        if (op==0) {
            if (alloc_off>=0 && code_off>=alloc_off) return 0
            idx+=1
        } else if (op==2) {
            if (alloc_off>=0 || code_off!=prolog) return 0
            alloc_off=code_off
            idx+=1
        } else if (op==1) {
            if (alloc_off>=0 || code_off!=prolog) return 0
            alloc_off=code_off
            if (info==0) idx+=2
            else if (info==1) idx+=3
            else return 0
        } else {
            return 0
        }
    }
    return (idx==codes)
}
# Prove only straight-line REP fills from the ABI entry, where DF is clear.
# Facts distinguish stack offsets from integers. Unknown instructions, changes
# to RSP outside the prologue, and arbitrary calls cannot establish the proof.
function rep_interval(n, offset, depth, wipe,  i,s,a,op,dst,src,k,size,pushes,probed,
                      regs,spills,saved,words,chunk_reg,arg,finish) {
    for (i=body_start[n];owner[i]==n;i++) {
        s=trim(source[i])
        if (s=="" || s ~ /^#/ || s ~ /^\.Lf[0-9]+_entry:$/ ||
            s ~ /^\.seh_(stackalloc [0-9]+|pushreg %r[a-z0-9]+|endprologue)$/) continue
        if (probed && !size && s!="subq %rax, %rsp") return 0
        if (s=="rep stosq") {
            if (words || regs["%rdi"]!="p:" offset || regs["%rax"]!="c:0" ||
                regs["%rcx"] !~ /^c:[0-9]+$/ || !valid_slot(offset,size)) return 0
            words=substr(regs["%rcx"],3)+0
            if (words<=0 || words>(size-offset)/8) return 0
            # AWK array indices are strings when iterated.
            for (k in spills) if (k+0>=offset && k+0<offset+8*words) delete spills[k]
            delete regs["%rdi"]
            regs["%rcx"]="c:0"
            continue
        }
        split(s,a,/[ ,]+/)
        op=a[1]; src=a[2]; dst=a[3]
        if (op ~ /^callq?$/) {
            if (s ~ /^callq? __chkstk$/ && target ~ /windows/ && !size && !probed &&
                regs["%rax"] ~ /^c:[0-9]+$/ && known_chkstk()) {
                # The checked freestanding probe restores RAX, RCX and RSP.
                probed=1
                continue
            }
            arg=wipe_arg(src,wipe)
            chunk_reg=(target ~ /windows/ ? "%rdx" : "%rsi")
            if (!words || !arg || s!=op " " src || regs[arg]!="p:" offset ||
                regs[chunk_reg] !~ /^c:[1-9][0-9]*$/ || depth!=size+8*pushes) return 0
            finish=i+1
            if (trim(source[finish])=="movl $0, %eax") finish++
            if (trim(source[finish++])!="addq $" size ", %rsp") return 0
            for (k=pushes;k>0;k--) if (trim(source[finish++])!="popq " saved[k]) return 0
            if (trim(source[finish])!="ret") return 0
            chunks[n]=substr(regs[chunk_reg],3)+0
            return words
        }
        if (!size && s ~ /^pushq %r[a-z0-9]+$/ && gp(src) && !probed) {
            saved[++pushes]=src
        } else if (!size && s ~ /^subq [$][0-9]+, %rsp$/ && !probed) {
            size=immediate(s)
            if (size<=0) return 0
        } else if (!size && s=="subq %rax, %rsp" && probed) {
            size=substr(regs["%rax"],3)+0
            if (size<=0 || size>2147483647) return 0
        } else if (s ~ /^movl [$][0-9]+, %[a-z0-9]+$/ && qword_reg(dst)) {
            k=immediate(s)
            if (k<0) return 0
            regs[qword_reg(dst)]="c:" k
        } else if (s ~ /^xorl %[a-z0-9]+, %[a-z0-9]+$/ && src==dst && qword_reg(dst)) {
            regs[qword_reg(dst)]="c:0"
        } else if (s ~ /^leaq [0-9]*\(%rsp\), %r[a-z0-9]+$/ && gp(dst) && valid_slot(displacement(src),size)) {
            regs[dst]="p:" displacement(src)
        } else if (s ~ /^movq %rsp, %r[a-z0-9]+$/ && gp(dst) && valid_slot(0,size)) {
            regs[dst]="p:0"
        } else if (s ~ /^movq %r[a-z0-9]+, %r[a-z0-9]+$/ && gp(src) && gp(dst)) {
            regs[dst]=regs[src]
        } else if (s ~ /^movq %r[a-z0-9]+, [0-9]*\(%rsp\)$/ && gp(src) && valid_slot(displacement(dst),size)) {
            spills[displacement(dst)]=regs[src]
        } else if (s ~ /^movq [0-9]*\(%rsp\), %r[a-z0-9]+$/ && gp(dst) && valid_slot(displacement(src),size)) {
            regs[dst]=spills[displacement(src)]
        } else return 0
    }
    return 0
}
# Classify one instruction for prove_local_wipe. Returns:
#   "none"   - writes no GP register
#   "call"   - direct/indirect call (clobbers all non-callee-saved GP regs)
#   "gp:<r>" - writes ONLY the single normalized 64-bit GP register <r>
#   "all"    - unknown or multi-write instruction (fail-closed: clobbers ALL GPs)
function classify_gp_write(s, op, ops, nops,  dst,dn) {
    if (op ~ /^callq?$/) return "call"
    if (op ~ /^(cmp|test|ucomis|comis|j|ret|nop|pushq?$)/) return "none"
    if (op ~ /^(movups|movaps|movdqu|movdqa|movsd|movss|xorps|xorpd|pxor|addsd|subsd|mulsd|divsd)$/) {
        if (nops==2 && (ops[2] ~ /^%xmm[0-9]+$/ || ops[2] ~ /\(/)) return "none"
        return "all"
    }
    if (nops==2 && op ~ /^(mov[bwlq]?|movabsq?|mov[zs][bw][wlq]|movsxd|lea[lq]?|add[bwlq]?|sub[bwlq]?|and[bwlq]?|or[bwlq]?|xor[bwlq]?|shl[bwlq]?|shr[bwlq]?|sar[bwlq]?|rol[bwlq]?|ror[bwlq]?|imul[wlq]?|cmov[a-z]+[wlq]?|bt[src]?[wlq]?|bsf[wlq]?|bsr[wlq]?|popcnt[wlq]?|tzcnt[wlq]?|lzcnt[wlq]?)$/) {
        dst=ops[2]
        if (dst=="%rsp" && op ~ /^(add|sub)q$/) return "rsp"
        if (dst ~ /\(/ || dst ~ /^%xmm[0-9]+$/) return "none"
        dn=norm_gp64(dst)
        if (dn!="") return "gp:" dn
        return "all"
    }
    if (nops==3 && op ~ /^imul[wlq]?$/) {
        dst=ops[3]
        dn=norm_gp64(dst)
        if (dn!="") return "gp:" dn
        return "all"
    }
    if (nops==1 && op ~ /^(inc|dec|neg|not|bswap|popq?|set[a-z]+)[bwlq]?$/) {
        dst=ops[1]
        if (dst ~ /\(/) return "none"
        dn=norm_gp64(dst)
        if (dn!="") return "gp:" dn
        return "all"
    }
    return "all"
}
# Prove every local stack-array wipe (`wipe_words_bang`) inside a scrub caller.
# Two-pass, flow-sound proof with strictly local state:
#   Pass 1 identifies callee-saved GP registers (%rbx,%rbp,%r12-%r15) that are
#     written EXACTLY ONCE in the entire function body (ignoring epilogue pops)
#     and whose single write is `leaq K(%rsp), %csr` / `movq %rsp, %csr` inside
#     the dominating entry basic block (before any branch or non-entry label).
#   Pass 2 tracks straight-line stack-pointer and constant facts, resetting all
#     non-invariant facts at every label, failing closed on any unknown or
#     multi-write instruction, and recording ALL local wipe intervals.
function prove_local_wipe(n,  i,s,op,rest,ops,nops,wcls,dn,k,r,ptr_reg,cnt_reg,off,cnt,found,idx,wipe_sym,
                          in_entry,saw_entry_lbl,in_ep,sp_off,cval,csr_writes,csr_entry_off,csr_entry_line,inv_off,inv_line) {
    delete sp_off; delete cval; delete csr_writes; delete csr_entry_off; delete csr_entry_line
    delete inv_off; delete inv_line
    wipe_sym="_tl_stdlib_crypto_secret_stdlib_crypto_secret_wipe_words_bang"
    ptr_reg=(target ~ /windows/ ? "%rcx" : "%rdi")
    cnt_reg=(target ~ /windows/ ? "%rdx" : "%rsi")

    # Pass 1: collect entry-block dominating single-def callee-saved stack pointers.
    in_entry=1; saw_entry_lbl=0; in_ep=0
    for (i=body_start[n];owner[i]==n;i++) {
        s=trim(source[i])
        if (s=="" || s ~ /^[#;]/ || (s ~ /^\./ && s !~ /:$/)) continue
        if (s ~ /:$/) {
            in_ep=0
            if (in_entry && !saw_entry_lbl && s ~ /^\.Lf[0-9]+_entry:$/) { saw_entry_lbl=1; continue }
            in_entry=0
            continue
        }
        op=s; sub(/[[:space:]].*$/, "", op)
        rest=s; if (!sub(/^[^[:space:]]+[[:space:]]+/, "", rest)) rest=""
        nops=split_ops(rest, ops)
        if (op ~ /^j/) { in_entry=0; in_ep=0; continue }
        if (op=="ret") { in_entry=0; in_ep=0; continue }
        if (op=="addq" && nops==2 && ops[2]=="%rsp") { in_ep=1; in_entry=0; continue }
        if (in_ep && op=="popq") continue
        in_ep=0
        wcls=classify_gp_write(s, op, ops, nops)
        if (wcls=="rsp") {
            delete csr_entry_off
            delete csr_entry_line
        } else if (wcls=="all") {
            csr_writes["%rbx"]+=2; csr_writes["%rbp"]+=2
            csr_writes["%r12"]+=2; csr_writes["%r13"]+=2
            csr_writes["%r14"]+=2; csr_writes["%r15"]+=2
        } else if (substr(wcls,1,3)=="gp:") {
            dn=substr(wcls,4)
            if (is_callee_saved(dn)) {
                csr_writes[dn]++
                if (in_entry && csr_writes[dn]==1) {
                    if (s ~ /^leaq [0-9]*\(%rsp\), %r[a-z0-9]+$/ && ops[2]==dn) {
                        k=displacement(ops[1])
                        if (k>=0 && k<reserve[n]) { csr_entry_off[dn]=k; csr_entry_line[dn]=i }
                    } else if (s ~ /^movq %rsp, %r[a-z0-9]+$/ && ops[2]==dn && reserve[n]>0) {
                        csr_entry_off[dn]=0; csr_entry_line[dn]=i
                    }
                }
            }
        }
    }
    for (r in csr_entry_off) {
        if (csr_writes[r]==1) {
            inv_off[r]=csr_entry_off[r]
            inv_line[r]=csr_entry_line[r]
        }
    }

    # Pass 2: straight-line local proof with invariant restoration at joins.
    found=0; saw_entry_lbl=0; in_entry=1
    for (i=body_start[n];owner[i]==n;i++) {
        s=trim(source[i])
        if (s=="" || s ~ /^[#;]/ || (s ~ /^\./ && s !~ /:$/)) continue
        if (s ~ /:$/) {
            if (in_entry && !saw_entry_lbl && s ~ /^\.Lf[0-9]+_entry:$/) { saw_entry_lbl=1; continue }
            in_entry=0
            delete sp_off
            delete cval
            for (r in inv_off) if (i>inv_line[r]) sp_off[r]=inv_off[r]
            continue
        }
        op=s; sub(/[[:space:]].*$/, "", op)
        rest=s; if (!sub(/^[^[:space:]]+[[:space:]]+/, "", rest)) rest=""
        nops=split_ops(rest, ops)
        if (op ~ /^j/) { in_entry=0; continue }
        if (op ~ /^callq?$/) {
            if (nops==1 && ops[1]==wipe_sym) {
                if (!(ptr_reg in sp_off) || !(cnt_reg in cval)) return 0
                off=sp_off[ptr_reg]; cnt=cval[cnt_reg]
                if (off<0 || off%8!=0 || cnt<=0 || off+8*cnt>reserve[n]) return 0
                idx=++local_wipe_count[n]
                local_wipe_off[n,idx]=off
                local_wipe_words[n,idx]=cnt
                found++
            }
            for (r in sp_off) if (!is_callee_saved(r)) delete sp_off[r]
            for (r in cval) if (!is_callee_saved(r)) delete cval[r]
            continue
        }
        if (s ~ /^leaq [0-9]*\(%rsp\), %r[a-z0-9]+$/ && nops==2 && gp(ops[2])) {
            k=displacement(ops[1])
            if (k>=0 && k<reserve[n]) sp_off[ops[2]]=k
            else delete sp_off[ops[2]]
            delete cval[ops[2]]
            continue
        }
        if (s ~ /^movq %rsp, %r[a-z0-9]+$/ && nops==2 && gp(ops[2])) {
            if (reserve[n]>0) sp_off[ops[2]]=0
            else delete sp_off[ops[2]]
            delete cval[ops[2]]
            continue
        }
        if (op=="movq" && nops==2 && gp(ops[1]) && gp(ops[2])) {
            if (ops[1] in sp_off) sp_off[ops[2]]=sp_off[ops[1]]; else delete sp_off[ops[2]]
            if (ops[1] in cval) cval[ops[2]]=cval[ops[1]]; else delete cval[ops[2]]
            continue
        }
        if (s ~ /^mov[lq] [$][0-9]+, %[a-z0-9]+$/ && nops==2) {
            dn=norm_gp64(ops[2])
            if (dn!="") {
                delete sp_off[dn]
                k=immediate(s)
                if (k>=0) cval[dn]=k; else delete cval[dn]
                continue
            }
        }
        if (s ~ /^xorl %[a-z0-9]+, %[a-z0-9]+$/ && nops==2 && ops[1]==ops[2]) {
            dn=norm_gp64(ops[2])
            if (dn!="") {
                delete sp_off[dn]
                cval[dn]=0
                continue
            }
        }
        wcls=classify_gp_write(s, op, ops, nops)
        if (wcls=="none") continue
        if (wcls=="rsp") { delete sp_off; continue }
        if (substr(wcls,1,3)=="gp:") {
            dn=substr(wcls,4)
            delete sp_off[dn]
            delete cval[dn]
            continue
        }
        # Fail closed on unknown or multi-write instructions.
        delete sp_off
        delete cval
    }
    return found
}
function extent(n,  best,i,c,d) {
    if (memo_done[n]) return memo[n]
    if (visiting[n]) fail("unexpected recursive crypto frame: " n)
    visiting[n]=1
    best=frame[n]+red[n]
    for (i=1;i<=edge_count[n];i++) {
        c=edge_target[n,i]
        if (!selected(c) || reclaim(c) || !(c in defined)) continue
        d=(edge_tail[n,i] ? 0 : frame[n]+8)+extent(c)
        if (d>best) best=d
    }
    visiting[n]=0; memo_done[n]=1; memo[n]=best
    return best
}
function out(s) { print s > (output "/probe.s") }
function emit_prologue_zero(n,  idx) {
    idx=++zero_site
    out("    movq %r10, _tl_scrub_probe_zero_r10(%rip)")
    out("    movq %r11, _tl_scrub_probe_zero_r11(%rip)")
    out("    leaq 0(%rsp), %r10")
    out("    leaq " reserve[n] "(%rsp), %r11")
    out(".Lscrub_zero_loop_" idx ":")
    out("    movq $0, (%r10)")
    out("    addq $8, %r10")
    out("    cmpq %r11, %r10")
    out("    jb .Lscrub_zero_loop_" idx)
    out("    movq _tl_scrub_probe_zero_r10(%rip), %r10")
    out("    movq _tl_scrub_probe_zero_r11(%rip), %r11")
}
# A tail jump leaves the return address on top of the stack. Popping it lets a
# call reclaim exactly the bytes that the jump does and return here, where RSP
# moves back below the retired caller frame for the same checks.
function instrument_call(line,n,kind,required,high,retired,  top,d,idx,w,badphase,after,original,plant_off,skip_plant,skip_restore,load_sentinel) {
    site++
    top=-high+8
    if (retired) { out("    popq _tl_scrub_probe_return(%rip)"); sub(/jmp/, "call", line) }
    # Preserve %r10/%r11 across instrumentation: scrub_*_bang are IPRA-eligible
    # so -O2 callers may keep live values in registers untouched by scrub.
    out("    movq %r10, _tl_scrub_probe_save_r10(%rip)")
    out("    movq %r11, _tl_scrub_probe_save_r11(%rip)")
    # Actual array-high slots contain ABI return/save/argument metadata, not
    # secret arithmetic values. See the reviewed per-frame disclosure.
    out("    movabsq $0x4d53435255425331, %r10")
    for (d=top;d<=required;d+=8) out("    movq %r10, -" d "(%rsp)")
    out("    movq " phase "(%rip), %r10")
    out("    leaq _tl_scrub_probe_hits(%rip), %r11")
    out("    addq $1, (%r11,%r10,8)")
    if (mutant_mode=="remove" || mutant_mode=="shrink") {
        badphase=mutant_phase
        original=".Lscrub_probe_original_" site
        after=".Lscrub_probe_after_" site
        out("    cmpq $" badphase ", %r10")
        out("    jne " original)
        if (mutant_mode=="shrink")
            for (d=top;d<top+64;d+=8) out("    movq $0, -" d "(%rsp)")
        out("    jmp " after); out(original ":"); out(line); out(after ":")
    } else if (!retired && (mutant_mode=="caller" || mutant_mode=="caller_unaligned")) {
        # A retired frame is reclaimed, so only a live one can hold the plant.
        badphase=mutant_phase
        if (mutant_mode=="caller") {
            plant_off=(reserve[n]>=8 ? int((reserve[n]/2)/8)*8 : 0)
        } else {
            plant_off=(frame[n]>=16 ? 3 : 0)
        }
        skip_plant=".Lscrub_probe_noplant_" site
        load_sentinel=".Lscrub_probe_plant_sentinel_" site
        out("    cmpq $" badphase ", %r10")
        out("    jne " skip_plant)
        out("    movq " plant_off "(%rsp), %r11")
        out("    movq %r11, _tl_scrub_probe_saved_slot(%rip)")
        out("    cmpq $2, " watch_count "(%rip)")
        out("    jbe " load_sentinel)
        out("    movq " watch_words "+16(%rip), %r11")
        out("    jmp .Lscrub_probe_plant_store_" site)
        out(load_sentinel ":")
        out("    movq " watch_words "(%rip), %r11")
        out(".Lscrub_probe_plant_store_" site ":")
        out("    movq %r11, " plant_off "(%rsp)")
        out(skip_plant ":")
        out(line)
    } else out(line)
    for (d=top;d<=required;d+=8) {
        out("    cmpq $0, -" d "(%rsp)")
        out("    je .Lscrub_probe_clean_" site "_" d)
        out("    addq $1, _tl_scrub_probe_failures(%rip)")
        out(".Lscrub_probe_clean_" site "_" d ":")
    }
    if (retired) out("    leaq -" retired "(%rsp), %rsp")
    for (idx=1;idx<=local_wipe_count[n]+0;idx++) {
        for (w=0;w<local_wipe_words[n,idx];w++) {
            d=local_wipe_off[n,idx]+8*w
            out("    cmpq $0, " d "(%rsp)")
            out("    je .Lscrub_probe_local_" site "_" idx "_" d)
            out("    addq $1, _tl_scrub_probe_failures(%rip)")
            out(".Lscrub_probe_local_" site "_" idx "_" d ":")
        }
    }
    if (frame[n]>=8) {
        out("    pushq %rcx")
        out("    pushq %rdx")
        out("    leaq 16(%rsp), %rcx")
        out("    movq $" frame[n] ", %rdx")
        out("    call _tl_scrub_probe_check_caller_frame")
        out("    popq %rdx")
        out("    popq %rcx")
    }
    if (!retired && (mutant_mode=="caller" || mutant_mode=="caller_unaligned")) {
        skip_restore=".Lscrub_probe_norestore_" site
        out("    movq " phase "(%rip), %r10")
        out("    cmpq $" badphase ", %r10")
        out("    jne " skip_restore)
        out("    movq _tl_scrub_probe_saved_slot(%rip), %r11")
        out("    movq %r11, " plant_off "(%rsp)")
        out(skip_restore ":")
    }
    out("    movq _tl_scrub_probe_save_r10(%rip), %r10")
    out("    movq _tl_scrub_probe_save_r11(%rip), %r11")
    if (retired) {
        out("    leaq " retired "(%rsp), %rsp")
        out("    pushq _tl_scrub_probe_return(%rip)")
        out("    ret")
    }
}
BEGIN {
    if (mutant=="0") { mutant_mode="none"; mutant_phase=0 }
    else if (mutant ~ /^[1-9][0-9]*$/) { mutant_mode="remove"; mutant_phase=mutant+0 }
    else if (mutant ~ /^-[1-9][0-9]*$/) { mutant_mode="shrink"; mutant_phase=-(mutant+0) }
    else if (mutant ~ /^c[1-9][0-9]*$/) { mutant_mode="caller"; mutant_phase=substr(mutant,2)+0 }
    else if (mutant ~ /^u[1-9][0-9]*$/) { mutant_mode="caller_unaligned"; mutant_phase=substr(mutant,2)+0 }
    else fail("invalid mutant specification: " mutant)
}
{
    sub(/\r$/, "")
    source[NR]=$0
    s=trim($0)
    # Track lowered Win64 .xdata/.pdata unwind tables so we can reject any
    # scrub caller whose unwind info saves registers or sets a frame pointer.
    if (s ~ /^\.pushsection \.xdata/) { in_xdata=1; xdata_cur=""; next }
    if (in_xdata && s ~ /^\.popsection/) { in_xdata=0; xdata_cur=""; next }
    if (in_xdata) {
        if (s ~ /^(__tl_xdata_|\.L_tl_xdata_)[A-Za-z0-9_.$]+:$/) {
            xdata_cur=substr(s,1,length(s)-1)
            if (!(xdata_cur in xdata_len)) xdata_len[xdata_cur]=0
        } else if (xdata_cur!="" && s ~ /^\.byte /) {
            xb=s; sub(/#.*$/, "", xb); sub(/^\.byte[[:space:]]+/, "", xb)
            xn=split(xb, xarr, /[[:space:]]*,[[:space:]]*/)
            for (xi=1;xi<=xn;xi++) {
                xv=decimal(trim(xarr[xi]))
                if (xv<0 || xv>255) xdata_bad[xdata_cur]=1
                else xdata_byte[xdata_cur,++xdata_len[xdata_cur]]=xv
            }
        }
        next
    }
    if (s ~ /^\.rva /) {
        xr=s; sub(/^\.rva[[:space:]]+/, "", xr); gsub(/,/, " ", xr)
        if (split(xr, xra, /[[:space:]]+/)==3) fn_xdata[xra[1]]=xra[3]
    }
    if (s ~ /^(__chkstk|"__tl_arg_entry:[0-9]+"):$/) {
        key=substr(s,1,length(s)-1)
        # Duplicate labels will not assemble, and must not supply proof either.
        if (key in label) fail("duplicate entry: " key)
        label[key]=NR
    }
    if (s ~ /^\.globl /) {
        split(s,a,/ +/); pending=a[2]; current=""
        if (pending ~ /_probe_phase$/) { phase=pending; phase_count++ }
        if (pending !~ /^_tl___global_init_/ && pending ~ /_probe_watch_words$/) {
            watch_words=pending; watch_words_count++
        }
        if (pending !~ /^_tl___global_init_/ && pending ~ /_probe_watch_count$/) {
            watch_count=pending; watch_count_count++
        }
    }
    # Non-capturing crypto lambdas also have local ABI entry thunks at opt1.
    if (s ~ /^\.L_tl_fn_entry_(__tl_lambda_)+stdlib_slashcrypto_.*:$/)
        pending=substr(s,1,length(s)-1)
    if (s==pending ":") { current=pending; defined[current]=1; body_start[current]=NR+1; pending=""; delete zero_xmm; delete zero_gp; next }
    # A lowered Win64 unwind replaces `.seh_endproc` with its end label.
    if (s ~ /^\.(size|section|seh_endproc)( |$)/ || s ~ /^\.L_tl_seh_end_[0-9]+:$/) {
        if (current!="" && in_epilogue[current]) bad_caller_frame[current]=1
        current=""; delete zero_xmm; delete zero_gp; next
    }
    owner[NR]=current
    if (current=="") next
    if (s=="rep stosq") has_rep[current]=1
    if (s ~ /^\.seh_stackalloc /) {
        v=decimal(substr(s,length(".seh_stackalloc ")+1))
        if (v<0) bad_geometry[current]=1
        else if (v>reserve[current]) reserve[current]=v
        next
    }
    if (s ~ /^\.seh_(savexmm|savereg|setframe)( |$)/) {
        bad_caller_frame[current]=1
        next
    }
    if (s ~ /^\.seh_pushreg( |$)/) {
        if (in_body[current] || sub_count[current]>0) bad_caller_frame[current]=1
        next
    }
    if (s==".seh_endprologue") {
        if (!in_body[current]) {
            if (seh_end_line[current] || post_sub_insn[current]) bad_caller_frame[current]=1
            seh_end_line[current]=NR
        } else {
            bad_caller_frame[current]=1
        }
        next
    }
    if (s ~ /^\./ && s !~ /:$/) next
    if (s=="" || s ~ /^[#;]/) next
    if (s ~ /^\.Lf/) in_body[current]=1
    if (!in_body[current] && sub_count[current]>0 && s !~ /:$/) {
        post_sub_insn[current]=1
        # Reject prologue XMM/GP register saves into [0..reserve) or setframe
        # after subq; zeroing [0..reserve) would wipe them or shift unwind offsets.
        if (s ~ /^mov[a-z]* %xmm[0-9]+, .*\(%rsp\)$/) bad_caller_frame[current]=1
        if (s ~ /^(movq %rsp|leaq [0-9]*\(%rsp\)), %rbp$/) bad_caller_frame[current]=1
    }
    if (!in_body[current] && s ~ /^(movq %rsp|leaq [0-9]*\(%rsp\)), %rbp$/) bad_caller_frame[current]=1
    if (s ~ /^leaveq?$/) bad_caller_frame[current]=1
    scrub_jump=(s ~ /^jmp _tl_stdlib_crypto_stack_scrub_/)
    if (in_epilogue[current]) {
        if (s ~ /^popq /) {
            ep_pops[current]++
            if (ep_pops[current]>prologue_push[current]) bad_caller_frame[current]=1
        } else if (s=="ret" || scrub_jump) {
            if (ep_pops[current]!=prologue_push[current]) bad_caller_frame[current]=1
            in_epilogue[current]=0
        } else {
            bad_caller_frame[current]=1
            in_epilogue[current]=0
        }
    } else if (scrub_jump && reserve[current]+prologue_push[current]>0) {
        bad_caller_frame[current]=1
    } else if (s ~ /^popq /) {
        if (reserve[current]==0 && prologue_push[current]>0) {
            in_epilogue[current]=1
            ep_pops[current]=1
        } else {
            bad_caller_frame[current]=1
        }
    }
    if (s ~ /^pushq /) {
        if (!in_body[current] && sub_count[current]==0) prologue_push[current]++
        else bad_caller_frame[current]=1
    }
    if (s ~ /^(subq|addq)[[:space:]]+[$].*,[[:space:]]*%rsp$/) {
        v=immediate(s)
        if (v<0) bad_geometry[current]=1
        else {
            if (v>reserve[current]) reserve[current]=v
            if (s ~ /^subq/) {
                if (in_body[current] || sub_count[current]>0) bad_caller_frame[current]=1
                sub_count[current]++
                sub_line[current]=NR
            }
            if (s ~ /^addq/) {
                if (add_seen[current] && last_add[current]!=v) bad_caller_frame[current]=1
                add_seen[current]=1
                last_add[current]=v; final_pops[current]=0
                in_epilogue[current]=1; ep_pops[current]=0
            }
        }
    } else if (s ~ /, %rsp$/) {
        if (s=="subq %rax, %rsp" && !in_body[current] && prev_insn[current] ~ /^callq? __chkstk$/ && sub_count[current]==0) {
            sub_count[current]++
            sub_line[current]=NR
        } else {
            bad_caller_frame[current]=1
        }
    }
    # A lowered `__chkstk` frame reserves the size loaded into %eax.
    if (s ~ /^movl [$].*, %eax$/) probe_size[current]=immediate(s)
    if (s ~ /^callq? __chkstk$/) {
        if (probe_size[current]<=0) bad_geometry[current]=1
        else if (probe_size[current]>reserve[current]) reserve[current]=probe_size[current]
    }
    if (s ~ /^popq / && last_add[current]) final_pops[current]++
    if (s ~ /, [^,]*\(%rsp\)$/) {
        t=s; sub(/^.*, /, "", t); sub(/\(%rsp\)$/, "", t)
        if (t!="") {
            v=decimal(t ~ /^-/ ? substr(t,2) : t)
            if (v<0) bad_geometry[current]=1
            else if (t ~ /^-/ && v>red[current]) red[current]=v
        }
    }
    if (s ~ /^leaq [^,]*\(%rsp\),/ && !array_offset_set[current]) {
        t=s; sub(/^leaq /,"",t); sub(/,.*/,"",t)
        array_offset[current]=displacement(t); array_offset_set[current]=1
    } else if (s ~ /^movq %rsp,/ && s !~ /^movq %rsp, %rbp$/ && !array_offset_set[current]) {
        array_offset[current]=0; array_offset_set[current]=1
    }
    if (s ~ /:$/) { delete zero_xmm; delete zero_gp }
    if (s ~ /^xorps %xmm[0-9]+, %xmm[0-9]+$/) {
        split(s, za, /[ ,]+/)
        if (za[2] == za[3]) zero_xmm[za[2]] = 1
        else delete zero_xmm[za[3]]
    } else if (s ~ /^xorl %[a-z0-9]+, %[a-z0-9]+$/) {
        split(s, za, /[ ,]+/)
        if (za[2] == za[3]) {
            zg = za[2]
            if (zg ~ /^%e/) { sub(/^%e/, "%r", zg); zero_gp[zg] = 1 }
            else if (zg ~ /^%r[0-9]+d$/) { sub(/d$/, "", zg); zero_gp[zg] = 1 }
        } else { delete zero_gp }
    } else if (s ~ /^(callq?|j|ret)/) {
        delete zero_xmm; delete zero_gp
    } else {
        if (s ~ /%xmm[0-9]+$/) {
            zr = s; sub(/^.*, /, "", zr); delete zero_xmm[zr]
        }
        if (s !~ /%[xyz]mm[0-9]+$/ && s ~ /%[a-z0-9]+$/) {
            delete zero_gp
        }
    }
    if (!wipe_seen[current] && s ~ /, [^,]*\(%[a-z0-9]+\)$/) {
        words=0
        if (s ~ /^movq [$]0,/) words=1
        else if (s ~ /^movups %xmm[0-9]+, /) {
            split(s, za, /[ ,]+/)
            if (za[2] in zero_xmm) words=2
        } else if (s ~ /^movq %xmm[0-9]+, /) {
            split(s, za, /[ ,]+/)
            if (za[2] in zero_xmm) words=1
        } else if (s ~ /^movq %r[a-z0-9]+, /) {
            split(s, za, /[ ,]+/)
            if (za[2] in zero_gp) words=1
        }
        if (words && reclaim(current)) {
            t=s; sub(/^.*, /,"",t)
            if (displacement(t)<0) bad_store[current]=1
            else init_words[current]+=words
        }
    }
    if (s ~ /^mov[lq] [$].*, %(esi|edx)$/) chunk_argument[current]=immediate(s)
    if (s ~ /^callq? _tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_wipe_chunks_bang$/) {
        wipe_seen[current]=1; chunks[current]=chunk_argument[current]
    }
    if (s ~ /^callq? _tl_stdlib_crypto_secret_stdlib_crypto_secret_wipe_words_bang$/) {
        has_local_wipe[current]=1
    }
    if (s !~ /:$/) {
        instructions[current]++
        prev_insn[current]=s
    }
    if (s ~ /^(callq?|jmp) /) {
        split(s,a,/ +/); i=++edge_count[current]; edge_target[current,i]=a[2]; edge_tail[current,i]=(a[1]=="jmp")
        if (a[2] ~ /^_tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_(block|setup|tree)_bang$/) {
            k=a[2]; sub(/^.*_scrub_/,"",k); sub(/_bang$/,"",k)
            has_scrub[current]=1; call_kind[NR]=k; call_tail[NR]=scrub_jump
        }
    }
    cls=""
    if (s ~ /^pushq %r11$/) cls="stack-probe-save"
    else if (s ~ /^pushq /) cls="callee-saved-copy"
    else if (s ~ /, -?[0-9]*\(%rsp\)$/ && s !~ /^(cmp|test)/)
        cls=(s ~ /^mov/ ? "spill-store" : "read-modify-write")
    if (cls=="spill-store") spill_stores[current]++
    if (cls!="") print current "\t" NR "\t" cls "\t" s > (output "/stack-destinations.tsv")
}
END {
    if (failed) exit 1
    if (phase_count!=1) fail("missing or ambiguous public probe phase")
    if (watch_words_count!=1 || watch_count_count!=1)
        fail("missing or ambiguous public probe watch table")
    print "kind\tlow\thigh-exclusive\twords\tchunks\tframe" > (output "/intervals.tsv")
    kinds[1]="block"; kinds[2]="setup"; kinds[3]="tree"
    prefix="_tl_stdlib_crypto_stack_scrub_stdlib_crypto_stack_scrub_"
    for (n in defined) frame[n]=reserve[n]+8*prologue_push[n]
    for (i=1;i<=3;i++) {
        k=kinds[i]; n=prefix k "_bang"
        d=last_add[n]+8*final_pops[n]
        if (has_rep[n]) {
            init_words[n]=rep_interval(n,array_offset[n],d,prefix "wipe_chunks_bang")
            if (!init_words[n]) fail("unproved REP STOSQ reclaim interval: " k)
        } else if (bad_store[n]) fail("unproved reclaim store displacement: " k)
        if (!(n in defined) || !array_offset_set[n] || array_offset[n]<0 || chunks[n]<=0)
            fail("missing reclaim body/array/wipe: " k)
        low[k]=-8-d+array_offset[n]; high[k]=low[k]+8*init_words[n]
        if (high[k]>-8 || low[k]>=high[k]) fail("invalid reclaim interval: " k)
        if (init_words[n]!=chunks[n]*init_words[prefix "block_bang"])
            fail("reclaim chunks do not cover initialized array: " k)
        print k "\t" low[k] "\t" high[k] "\t" init_words[n] "\t" chunks[n] "\t" d > (output "/intervals.tsv")
    }
    if (chunks[prefix "block_bang"]!=1) fail("block cost requires exactly one chunk")
    cost=instructions[prefix "block_bang"]+instructions[prefix "wipe_chunks_bang"]+1
    if (has_rep[prefix "block_bang"]) cost+=init_words[prefix "block_bang"]-1
    print "block-scrub-path-instructions\t" cost > (output "/cost.tsv")
    if (target ~ /windows/ && opt==2 && cost>450) fail("Windows block scrub exceeds 450 instructions")
    for (n in defined) {
        if (!selected(n)) continue
        if (bad_geometry[n]) fail("unproved stack geometry: " n)
        if (!reclaim(n)) unused=extent(n)
    }
    print "caller\treserve\tpushes\tframe\tzero-line\tlocal-wipe-count\tlocal-wipe-words" > (output "/caller-frames.tsv")
    for (n in defined) {
        if (!has_scrub[n]) continue
        if (bad_caller_frame[n] || (reserve[n]%8)!=0 || (add_seen[n] && last_add[n]!=reserve[n]))
            fail("unproved scrub caller frame geometry: " n)
        if (target ~ /windows/ && (n in fn_xdata)) {
            xn=fn_xdata[n]
            if (xdata_bad[xn] || !xdata_is_safe(xn))
                fail("unproved scrub caller Win64 unwind info: " n)
        }
        if (reserve[n]>0) {
            zero_line[n]=(seh_end_line[n] ? seh_end_line[n] : sub_line[n])
            if (!zero_line[n]) fail("missing prologue allocation for scrub caller: " n)
            zero_at_line[zero_line[n]]=n
        }
        total_wipe_words=0
        if (has_local_wipe[n]) {
            if (!prove_local_wipe(n))
                fail("unproved local wipe_words_bang in scrub caller: " n)
            max_wipe=0
            for (wi=1;wi<=local_wipe_count[n];wi++) {
                total_wipe_words+=local_wipe_words[n,wi]
                if (local_wipe_words[n,wi]>max_wipe) max_wipe=local_wipe_words[n,wi]
            }
            if (n=="_tl_stdlib_crypto_aes_core_stdlib_crypto_aes_core_cipher_bang" && max_wipe<8)
                fail("incomplete local wipe_words_bang in cipher_bang: " max_wipe)
        } else if (n=="_tl_stdlib_crypto_aes_core_stdlib_crypto_aes_core_cipher_bang") {
            fail("missing local wipe_words_bang in cipher_bang")
        }
        print n "\t" (reserve[n]+0) "\t" (prologue_push[n]+0) "\t" (frame[n]+0) "\t" (zero_line[n]+0) "\t" (local_wipe_count[n]+0) "\t" total_wipe_words > (output "/caller-frames.tsv")
    }
    # Keep the D-C150 opt1 ceilings in the same emitted-code coverage boundary.
    if (opt==1) {
        if (spill_stores["_tl_stdlib_crypto_ghash_core_stdlib_crypto_ghash_core_multiply_bang"]>38)
            fail("D-C150 GHASH store ceiling exceeded")
        if (spill_stores["_tl_stdlib_crypto_aes128_gcm_stdlib_crypto_aes128_gcm_gctr_bang"]>31)
            fail("D-C150 GCTR store ceiling exceeded")
    }
    print "caller\tline\tkind\tderived-depth\trequired-depth" > (output "/coverage.tsv")
    for (line_number=1;line_number<=NR;line_number++) {
        if (!(line_number in call_kind)) continue
        n=owner[line_number]; k=call_kind[line_number]
        # The scrubber starts above the frame and return address that a tail
        # jump retired, so its window must reach that much deeper.
        retired=(call_tail[line_number] ? frame[n]+8 : 0)
        depth=(retired ? retired+red[n] : 0)
        for (j=1;j<=edge_count[n];j++) {
            c=edge_target[n,j]
            if (!selected(c) || reclaim(c) || !(c in defined)) continue
            if (k=="setup" && c !~ /^_tl_stdlib_crypto_aes_core_/) continue
            d=retired+(edge_tail[n,j] ? -frame[n] : 8)+extent(c)
            if (d>depth) depth=d
        }
        floor=(k=="block" ? (target ~ /windows/ ? 816 : 728) : k=="setup" ? (target ~ /windows/ ? 1456 : 1304) : (target ~ /windows/ ? 5360 : 5144))
        required[line_number]=int((depth>floor ? depth : floor)+7)/8
        required[line_number]=int(required[line_number])*8
        if (low[k]>-required[line_number]) fail("under-coverage: " n " " k " needs " required[line_number] " low=" low[k])
        print n "\t" line_number "\t" k "\t" depth "\t" required[line_number] > (output "/coverage.tsv")
    }
    for (line_number=1;line_number<=NR;line_number++) {
        line=source[line_number]; s=trim(line)
        if (line_number in call_kind) {
            k=call_kind[line_number]
            n=owner[line_number]
            instrument_call(line,n,k,required[line_number],high[k],call_tail[line_number] ? frame[n]+8 : 0)
            continue
        }
        if (owner[line_number]=="main" && s=="ret") {
            bad=".Lscrub_probe_bad_" line_number; good=bad "_done"
            out("    cmpq $0, _tl_scrub_probe_failures(%rip)"); out("    jne " bad)
            out("    cmpq $2, " watch_count "(%rip)"); out("    jb " bad)
            for (i=1;i<=phases;i++) { out("    cmpq $1, _tl_scrub_probe_hits+" (8*i) "(%rip)"); out("    jne " bad) }
            out("    jmp " good); out(bad ":"); out("    movq $1, %rax"); out(good ":")
            main_exits++
        }
        out(line)
        if (line_number in zero_at_line) {
            emit_prologue_zero(zero_at_line[line_number])
        }
    }
    if (!site || !main_exits) fail("missing live call sites or main exit")
    out(".text")
    out(".p2align 4")
    out("_tl_scrub_probe_check_caller_frame:")
    out("    pushq %rax")
    out("    pushq %r8")
    out("    pushq %r9")
    out("    pushq %r10")
    out("    pushq %r11")
    out("    cmpq $8, %rdx")
    out("    jb .Lscrub_cf_done")
    out("    movq " watch_count "(%rip), %r8")
    out("    testq %r8, %r8")
    out("    jle .Lscrub_cf_done")
    out("    leaq " watch_words "(%rip), %r9")
    out("    subq $7, %rdx")
    out("    xorl %r10d, %r10d")
    out(".Lscrub_cf_off:")
    out("    movq (%rcx,%r10,1), %rax")
    out("    xorl %r11d, %r11d")
    out(".Lscrub_cf_word:")
    out("    cmpq (%r9,%r11,8), %rax")
    out("    jne .Lscrub_cf_next")
    out("    addq $1, _tl_scrub_probe_failures(%rip)")
    out(".Lscrub_cf_next:")
    out("    addq $1, %r11")
    out("    cmpq %r8, %r11")
    out("    jb .Lscrub_cf_word")
    out("    addq $1, %r10")
    out("    cmpq %rdx, %r10")
    out("    jb .Lscrub_cf_off")
    out(".Lscrub_cf_done:")
    out("    popq %r11")
    out("    popq %r10")
    out("    popq %r9")
    out("    popq %r8")
    out("    popq %rax")
    out("    ret")
    out(".data"); out(".p2align 3"); out("_tl_scrub_probe_failures:"); out("    .quad 0")
    out("_tl_scrub_probe_saved_slot:"); out("    .quad 0")
    out("_tl_scrub_probe_return:"); out("    .quad 0")
    out("_tl_scrub_probe_save_r10:"); out("    .quad 0")
    out("_tl_scrub_probe_save_r11:"); out("    .quad 0")
    out("_tl_scrub_probe_zero_r10:"); out("    .quad 0")
    out("_tl_scrub_probe_zero_r11:"); out("    .quad 0")
    out("_tl_scrub_probe_hits:"); out("    .zero " (8*(phases+1)))
    print "crypto-stack-scrub: target=" target " opt=" opt " sites=" site " mutant=" mutant " block-path=" cost
}
' "$assembly"
