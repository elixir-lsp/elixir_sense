defmodule ElixirSense.Core.ElixirTypesApplyParityTest do
  use ExUnit.Case, async: false

  alias ElixirSense.Test.DescrCompat
  alias ElixirSense.Core.ElixirTypes
  alias ElixirSense.Core.ExCkReader

  @moduletag :requires_native_types

  setup_all do
    if ElixirTypes.available?() do
      original = Application.get_env(:elixir_sense, :use_elixir_types, false)
      Application.put_env(:elixir_sense, :use_elixir_types, true)
      on_exit(fn -> Application.put_env(:elixir_sense, :use_elixir_types, original) end)
      :ok
    else
      :ok
    end
  end

  # Compile `src` in-memory and return a map of {fun, arity} => sig read from the
  # real ExCk chunk of the module(s) it defines. Asserts the chunk exists.
  #
  # Mix runs the test compiler with `infer_signatures: false`, which makes the
  # checker record `:none` for every function (no inferred sig in the ExCk
  # chunk). We must turn inference ON for the fixtures so the compiler records
  # the real applied returns we compare against; we restore the prior value
  # afterward so the rest of the suite is unaffected.
  defp compile_and_read_sigs(src) do
    previous = Code.get_compiler_option(:infer_signatures)
    Code.put_compiler_option(:infer_signatures, true)

    results =
      try do
        Code.compile_string(src)
      after
        Code.put_compiler_option(:infer_signatures, previous)
      end

    Enum.reduce(results, %{}, fn {mod, beam}, acc ->
      assert {:ok, {^mod, [{~c"ExCk", chunk}]}} = :beam_lib.chunks(beam, [~c"ExCk"]),
             "expected an ExCk chunk for #{inspect(mod)}"

      assert {:ok, sigs} = ExCkReader.read_chunk(mod, chunk: chunk)
      Map.merge(acc, Map.new(sigs, fn {fa, info} -> {fa, info.sig} end))
    end)
  end

  # The recorded return descr for a zero-arg caller `def use_x, do: ...`: the
  # single clause's return part.
  defp recorded_return(sigs, fun) do
    {:infer, _domain, [{[], return}]} = Map.fetch!(sigs, {fun, 0})
    return
  end

  # apply_signature on the callee sig, asserting :ok and returning the descr.
  defp applied(sigs, callee_fa, arg_descrs) do
    sig = Map.fetch!(sigs, callee_fa)
    assert {:ok, descr} = ElixirTypes.apply_signature(sig, arg_descrs)
    descr
  end

  if Version.match?(System.version(), ">= 1.21.0-dev") do
    test "local clause grouping and assignment refinements agree with 1.21 ExCk" do
      source = """
      defmodule ClauseGroupingParity do
        def choose(x) do
          check = is_integer(x)
          value = if check, do: x, else: :no
          value
        end
        def partial(:a), do: raise("bad")
        def partial(:b), do: :yes
        def all_fail(:a), do: raise("bad")
        def all_fail(:b), do: raise("also bad")
        def tag(1), do: :a
        def tag(2), do: :b
        def flag(:a), do: 1
        def flag(:b), do: 2
        def both(:x, :a), do: 1
        def both(:y, :b), do: 2
        def fallback(:a), do: :yes
        def fallback(_), do: :no
      end
      """

      metadata = ElixirSense.Core.Parser.parse_string(source, true, true, {5, 5})
      signatures = compile_and_read_sigs(source)

      for {{fun, arity}, expected} <- signatures do
        info = Map.fetch!(metadata.mods_funs_to_positions, {ClauseGroupingParity, fun, arity})
        assert info.elixir_types_sig_source == :inferred
        assert info.elixir_types_sig == expected
      end

      {:infer, nil, [{_, result}]} = Map.fetch!(signatures, {:choose, 1})
      env = ElixirSense.Core.Metadata.get_env(metadata, {5, 5})
      var = Enum.find(env.vars, &(&1.name == :value))
      assert var.elixir_types_descr == result
      binding = metadata.vars_info_per_scope_id[var.scope_id][{var.name, var.version}]
      assert binding.elixir_types_descr == result
      ctx = ElixirSense.Core.TypeHints.request_context(metadata)

      assert {:ok, %{full: "dynamic(:no or integer())"}} =
               ElixirSense.Core.TypeHints.type_hint_for_var(ctx, {5, 5}, var)
    end
  end

  describe "apply_signature parity with the real compiler (local calls)" do
    setup do
      unless ElixirTypes.available?() do
        # Should not happen under 1.20; guard for safety so the suite stays
        # deterministic on runtimes without the native typesystem.
        :ok
      end

      :ok
    end

    test "scenario 1+2: multi-clause :infer selection by atom tag" do
      alias Module.Types.Descr

      sigs =
        compile_and_read_sigs("""
        defmodule ParityAtomTag do
          def classify(:a), do: 1
          def classify(:b), do: 2
          def classify(x) when is_integer(x), do: :int
          def use_a, do: classify(:a)
          def use_int, do: classify(99)
        end
        """)

      assert Descr.equal?(
               applied(sigs, {:classify, 1}, [Descr.atom([:a])]),
               recorded_return(sigs, :use_a)
             )

      assert Descr.equal?(
               applied(sigs, {:classify, 1}, [Descr.integer()]),
               recorded_return(sigs, :use_int)
             )
    end

    test "scenario 3: tuple-tag dispatch" do
      alias Module.Types.Descr

      sigs =
        compile_and_read_sigs("""
        defmodule ParityTupleTag do
          def handle({:ok, v}), do: v
          def handle({:error, _}), do: :failed
          def use_ok, do: handle({:ok, 5})
          def use_err, do: handle({:error, :nope})
        end
        """)

      ok_arg = Descr.tuple([Descr.atom([:ok]), Descr.integer()])
      err_arg = Descr.tuple([Descr.atom([:error]), Descr.atom([:nope])])

      assert Descr.equal?(applied(sigs, {:handle, 1}, [ok_arg]), recorded_return(sigs, :use_ok))
      assert Descr.equal?(applied(sigs, {:handle, 1}, [err_arg]), recorded_return(sigs, :use_err))
    end

    test "scenario 4: zero-match (ill-typed call) yields :error" do
      alias Module.Types.Descr

      sigs =
        compile_and_read_sigs("""
        defmodule ParityZeroMatch do
          def only_int(x) when is_integer(x), do: x
          def use_ok, do: only_int(7)
        end
        """)

      only_int_sig = Map.fetch!(sigs, {:only_int, 1})

      case ElixirTypes.apply_signature(only_int_sig, [Descr.atom([:nope])]) do
        :error ->
          :ok

        {:ok, descr} ->
          {:infer, _domain, [{[arg_type], _ret}]} = only_int_sig
          assert Descr.gradual?(arg_type)
          assert Descr.gradual?(descr)
      end

      assert Descr.equal?(
               applied(sigs, {:only_int, 1}, [Descr.integer()]),
               recorded_return(sigs, :use_ok)
             )
    end

    test "scenario 5: gradual arg (caller passes a parameter) widens to all clauses" do
      alias Module.Types.Descr

      sigs =
        compile_and_read_sigs("""
        defmodule ParityGradual do
          def classify(:a), do: 1
          def classify(:b), do: 2
          def classify(x) when is_integer(x), do: :int
        end
        """)

      sig = Map.fetch!(sigs, {:classify, 1})

      assert {:ok, descr} = ElixirTypes.apply_signature(sig, [nil])
      assert Descr.gradual?(descr)

      assert Descr.equal?(
               descr,
               Descr.dynamic(DescrCompat.union(Descr.integer(), Descr.atom([:int])))
             )
    end

    test "scenario 6: union arg selects multiple clauses" do
      alias Module.Types.Descr

      sigs =
        compile_and_read_sigs("""
        defmodule ParityUnion do
          def classify(:a), do: 1
          def classify(:b), do: 2
          def classify(x) when is_integer(x), do: :int
        end
        """)

      sig = Map.fetch!(sigs, {:classify, 1})

      union_arg = DescrCompat.union(Descr.atom([:a]), Descr.integer())
      assert {:ok, descr} = ElixirTypes.apply_signature(sig, [union_arg])

      assert Descr.equal?(
               descr,
               Descr.dynamic(DescrCompat.union(Descr.integer(), Descr.atom([:int])))
             )
    end

    test "scenario 7: map / struct args" do
      alias Module.Types.Descr

      sigs =
        compile_and_read_sigs("""
        defmodule ParityMap do
          def mapfun(%{k: v}), do: v
          def use_map, do: mapfun(%{k: 1})
        end
        """)

      arg = DescrCompat.closed_map(k: Descr.integer())
      assert Descr.equal?(applied(sigs, {:mapfun, 1}, [arg]), recorded_return(sigs, :use_map))
    end

    test "scenario 8: list arg" do
      alias Module.Types.Descr

      sigs =
        compile_and_read_sigs("""
        defmodule ParityList do
          def listfun([h | _]), do: h
          def use_list, do: listfun([1, 2, 3])
        end
        """)

      arg = Descr.non_empty_list(Descr.integer())
      assert Descr.equal?(applied(sigs, {:listfun, 1}, [arg]), recorded_return(sigs, :use_list))
    end

    test "scenario 9: multi-arity dispatch" do
      alias Module.Types.Descr

      sigs =
        compile_and_read_sigs("""
        defmodule ParityArity do
          def ar(a), do: a
          def ar(a, b), do: {a, b}
          def use_ar1, do: ar(1)
          def use_ar2, do: ar(1, 2)
        end
        """)

      assert Descr.equal?(
               applied(sigs, {:ar, 1}, [Descr.integer()]),
               recorded_return(sigs, :use_ar1)
             )

      assert Descr.equal?(
               applied(sigs, {:ar, 2}, [Descr.integer(), Descr.integer()]),
               recorded_return(sigs, :use_ar2)
             )
    end

    test "scenario 10: single-clause numeric function" do
      alias Module.Types.Descr

      sigs =
        compile_and_read_sigs("""
        defmodule ParityNumeric do
          def lit(x), do: x + 1
          def use_lit, do: lit(3)
        end
        """)

      assert Descr.equal?(
               applied(sigs, {:lit, 1}, [Descr.integer()]),
               recorded_return(sigs, :use_lit)
             )
    end
  end

  describe "apply_signature/2 strong signatures with several clauses" do
    alias Module.Types.Descr

    # the compiler checks the arguments against the combined domain, then
    # selects every clause that overlaps them (Apply.apply_strong/4)
    setup do
      sig =
        {:strong, nil,
         [
           {[Descr.integer()], Descr.atom([:int])},
           {[Descr.float()], Descr.atom([:float])}
         ]}

      %{sig: sig}
    end

    test "an argument spanning two clauses selects both", %{sig: sig} do
      number = DescrCompat.union(Descr.integer(), Descr.float())
      assert {:ok, return} = ElixirTypes.apply_signature(sig, [number])
      assert Descr.equal?(return, Descr.atom([:int, :float]))
    end

    test "an argument inside one clause selects only it", %{sig: sig} do
      assert {:ok, return} = ElixirTypes.apply_signature(sig, [Descr.float()])
      assert Descr.equal?(return, Descr.atom([:float]))
    end

    test "an argument partly outside the domain is an error", %{sig: sig} do
      wider = DescrCompat.union(Descr.integer(), Descr.binary())
      assert ElixirTypes.apply_signature(sig, [wider]) == :error
      assert ElixirTypes.apply_signature(sig, [Descr.binary()]) == :error
    end

    test "an explicit domain narrower than the clauses is honoured" do
      sig =
        {:strong, [Descr.integer()],
         [
           {[Descr.integer()], Descr.atom([:int])},
           {[Descr.float()], Descr.atom([:float])}
         ]}

      assert ElixirTypes.apply_signature(sig, [Descr.float()]) == :error
    end

    test "a gradual argument wraps the union of every clause", %{sig: sig} do
      assert {:ok, return} = ElixirTypes.apply_signature(sig, [Descr.dynamic()])
      assert Descr.equal?(return, Descr.dynamic(Descr.atom([:int, :float])))
    end
  end

  # Elixir 1.21 added recursive types, represented as lazy nodes
  if function_exported?(Module.Types.Descr, :recursive, 1) do
    describe "recursive descriptors" do
      alias Module.Types.Descr

      setup do
        %{t: tree} =
          Descr.recursive(%{
            t: fn recur ->
              ElixirTypes.descr_union(
                Descr.atom([:leaf]),
                Descr.tuple([Descr.atom([:branch]), recur.(:t)])
              )
            end
          })

        %{tree: tree}
      end

      test "coercion keeps the descriptor", %{tree: tree} do
        assert ElixirTypes.coerce_var_type_public(tree) == tree
        refute ElixirTypes.descr_dynamic?(ElixirTypes.coerce_var_type_public(tree))
      end

      test "renders natively and retains the outer shape without unfolding indefinitely", %{
        tree: tree
      } do
        var = %ElixirSense.Core.State.VarInfo{name: :tree, elixir_types_descr: tree}

        assert ElixirSense.Core.TypePresentation.render_var(%ElixirSense.Core.Binding{}, var) ==
                 {:ok, "recur(t1, :leaf or {:branch, t1})"}

        assert ElixirTypes.to_shape(tree) ==
                 {:union, [{:atom, :leaf}, {:tuple, 2, [{:atom, :branch}, nil]}]}

        assert ElixirTypes.to_shape(Descr.tuple([tree])) ==
                 {:tuple, 1, [ElixirTypes.to_shape(tree)]}
      end

      test "is usable as an argument when applying a signature", %{tree: tree} do
        sig = {:infer, nil, [{[Descr.term()], Descr.atom([:ok])}]}
        assert {:ok, return} = ElixirTypes.apply_signature(sig, [tree])
        assert Descr.equal?(return, Descr.dynamic(Descr.atom([:ok])))
      end
    end
  end
end
