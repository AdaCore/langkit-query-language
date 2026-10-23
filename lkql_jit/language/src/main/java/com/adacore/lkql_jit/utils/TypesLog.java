//
//  Copyright (C) 2005-2026, AdaCore
//  SPDX-License-Identifier: GPL-3.0-or-later
//

package com.adacore.lkql_jit.utils;

import com.adacore.langkit_support.LangkitSupport;
import com.adacore.langkit_support.LangkitSupport.AnalysisUnit;
import com.adacore.lkql_jit.Constants;
import com.adacore.lkql_jit.values.LKQLNull;
import com.adacore.lkql_jit.values.LKQLObject;
import com.adacore.lkql_jit.values.interop.LKQLList;
import com.adacore.lkql_jit.values.interop.LKQLStream;
import com.adacore.lkql_jit.values.iterators.LKQLStreamIterator;
import com.oracle.truffle.api.CompilerDirectives;
import com.oracle.truffle.api.source.SourceSection;
import java.io.IOException;
import java.io.Writer;
import java.math.BigInteger;
import java.util.Comparator;
import java.util.HashMap;

public class TypesLog {

    /* Maximum number of items read from every streams (prevent infinite loops) */
    private static final int MAX_STREAM_READ = 0x1000;

    /* Internal hashmap of source code locations to type variable. */
    private HashMap<ObservationLocation, TVar> internal = new HashMap<>();

    private final LangkitSupport.Reflection.Library targetLibrary;

    public TypesLog(LangkitSupport.Reflection.Library targetLibrary) {
        this.targetLibrary = targetLibrary;
    }

    /* Runtime function to call for nodes to observe types. */
    @CompilerDirectives.TruffleBoundary
    public void observe(SourceSection target, Object obj) {
        final var entry = new ObservationLocation(
            target.getSource().getPath(),
            target.getStartLine(),
            target.getStartColumn(),
            target.getEndLine(),
            target.getEndColumn()
        );
        final var type = infer(obj);
        internal.merge(entry, type, TVar::unify);
    }

    private TVar infer(Object obj) {
        return switch (obj) {
            case Integer _, Long _, BigInteger _ -> new MonoVar("Int");
            case Boolean _ -> new MonoVar("Bool");
            case String _ -> new MonoVar("String");
            case AnalysisUnit _ -> new MonoVar("AnalysisUnit");
            case LKQLList l -> {
                TVar v = new Bottom();
                for (int i = 0; i < l.size(); i++) {
                    v = v.unify(infer(l.get(i)));
                }
                yield new ListVar(v);
            }
            case LKQLStream s -> {
                TVar v = new Bottom();
                final var it = new LKQLStreamIterator(s);
                for (int i = 0; i < MAX_STREAM_READ && it.hasNext(); i++) {
                    v = v.unify(infer(it.next()));
                }
                yield new StreamVar(v);
            }
            case LKQLNull _ -> new NullVar();
            case LangkitSupport.NodeInterface n -> new NodeVar(n.getClass());
            case LangkitSupport.RewritingNodeInterface _ -> new RewritingNodeVar();
            case LKQLObject o -> {
                final var map = o.asMap();
                final var tag = (String) map.get(Constants.STRUCT_TYPE_TAG);
                if (tag == null) yield new Bottom();
                if (tag.equals("Rec")) {
                    final var ret = infer(map.get("ret"));
                    final var nxt = infer(map.get("nxt"));
                    yield new RecVar(ret, nxt);
                }
                if (tag.equals("Pair")) {
                    final var fst = infer(map.get("fst"));
                    final var snd = infer(map.get("snd"));
                    yield new PairVar(fst, snd);
                } else {
                    yield new MonoVar(tag);
                }
            }
            default -> new Bottom();
        };
    }

    private String serializeTVar(TVar tvar) {
        return switch (tvar) {
            case TypesLog.Top() -> "Error";
            case TypesLog.MonoVar(String t) -> t;
            case TypesLog.ListVar(TVar t) -> "List[" + serializeTVar(t) + "]";
            case TypesLog.StreamVar(TVar t) -> "Stream[" + serializeTVar(t) + "]";
            case TypesLog.NodeVar(Class<?> t) -> t.getSimpleName();
            case TypesLog.NullVar() -> "AdaNode";
            case TypesLog.RewritingNodeVar() -> "RewritingNode";
            case TypesLog.RecVar(TVar ret, TVar nxt) -> {
                var nxtList = nxt.unify(new ListVar(new Bottom()));
                var retList = ret.unify(new ListVar(new Bottom()));
                yield "Rec[" +
                serializeTVar(nxtList instanceof ListVar l ? l.t : nxtList) +
                "," +
                serializeTVar(retList instanceof ListVar l ? l.t : retList) +
                "]";
            }
            case TypesLog.PairVar(TVar fst, TVar snd) -> "Pair[" +
            serializeTVar(fst) +
            "," +
            serializeTVar(snd) +
            "]";
            case TypesLog.Bottom() -> "Any";
        };
    }

    /* Serialize the log to the given writer in a human readable format. */
    public void serialize(Writer writer) throws IOException {
        final var entries = internal
            .entrySet()
            .stream()
            .sorted(Comparator.comparing(HashMap.Entry::getKey))
            .toList();
        for (var e : entries) {
            writer
                .append(e.getKey().toString())
                .append(' ')
                .append(serializeTVar(e.getValue()))
                .append(System.lineSeparator());
        }
    }

    /* Record holding location information for an observed type. */
    public record ObservationLocation(
        String path,
        int lineStart,
        int colStart,
        int lineEnd,
        int colEnd
    ) implements Comparable<ObservationLocation> {
        @Override
        public String toString() {
            return path + ":" + lineStart + ":" + colStart + ":" + lineEnd + ":" + colEnd;
        }

        public int compareTo(ObservationLocation other) {
            return Comparator.comparing(ObservationLocation::path)
                .thenComparingInt(ObservationLocation::lineStart)
                .thenComparingInt(ObservationLocation::colStart)
                .thenComparingInt(ObservationLocation::lineEnd)
                .thenComparingInt(ObservationLocation::colEnd)
                .compare(this, other);
        }
    }

    // ----- Type unification framework -----

    sealed interface TVar {
        TVar unify(TVar other);
    }

    record Top() implements TVar {
        @Override
        public TVar unify(TVar other) {
            return this;
        }
    }

    record MonoVar(String t) implements TVar {
        @Override
        public TVar unify(TVar other) {
            return switch (other) {
                case MonoVar(String o) when t.equals(o) -> this;
                case Bottom() -> this;
                default -> new Top();
            };
        }
    }

    record ListVar(TVar t) implements TVar {
        @Override
        public TVar unify(TVar other) {
            return switch (other) {
                case ListVar(TVar o) -> new ListVar(t.unify(o));
                case Bottom() -> this;
                default -> new Top();
            };
        }
    }

    record StreamVar(TVar t) implements TVar {
        @Override
        public TVar unify(TVar other) {
            return switch (other) {
                case StreamVar(TVar o) -> new StreamVar(t.unify(o));
                case Bottom() -> this;
                default -> new Top();
            };
        }
    }

    record NodeVar(Class<?> t) implements TVar {
        @Override
        public TVar unify(TVar other) {
            return switch (other) {
                case NodeVar(Class<?> o) -> {
                    if (t.isAssignableFrom(o)) yield new NodeVar(t);
                    while (!o.isAssignableFrom(t)) {
                        // safe because if o is the base node, we don't go into this branch
                        o = o.getSuperclass();
                    }
                    yield new NodeVar(o);
                }
                case NullVar() -> this;
                case RewritingNodeVar() -> other;
                case Bottom() -> this;
                default -> new Top();
            };
        }
    }

    record NullVar() implements TVar {
        @Override
        public TVar unify(TVar other) {
            return switch (other) {
                case NodeVar(Class<?> _) -> other;
                case NullVar() -> this;
                case RewritingNodeVar() -> other;
                case Bottom() -> this;
                default -> new Top();
            };
        }
    }

    record RewritingNodeVar() implements TVar {
        public TVar unify(TVar other) {
            return switch (other) {
                case NodeVar(Class<?> _) -> this;
                case NullVar() -> this;
                case Bottom() -> this;
                default -> new Top();
            };
        }
    }

    record RecVar(TVar ret, TVar nxt) implements TVar {
        @Override
        public TVar unify(TVar other) {
            return switch (other) {
                case RecVar(TVar otherRet, TVar otherNxt) -> new RecVar(
                    ret.unify(otherRet),
                    nxt.unify(otherNxt)
                );
                case Bottom() -> this;
                default -> new Top();
            };
        }
    }

    record PairVar(TVar fst, TVar snd) implements TVar {
        @Override
        public TVar unify(TVar other) {
            return switch (other) {
                case PairVar(TVar otherFst, TVar otherSnd) -> new PairVar(
                    fst.unify(otherFst),
                    snd.unify(otherSnd)
                );
                case Bottom() -> this;
                default -> new Top();
            };
        }
    }

    record Bottom() implements TVar {
        @Override
        public TVar unify(TVar other) {
            return other;
        }
    }
}
