defmodule ElixirSense.Core.TypeHintsRegressionTest do
  use ExUnit.Case, async: false

  alias ElixirSense.Core.Binding
  alias ElixirSense.Core.Metadata
  alias ElixirSense.Core.Parser
  alias ElixirSense.Core.State
  alias ElixirSense.Core.TypeHints

  setup do
    original = Application.get_env(:elixir_sense, :use_elixir_types, false)
    Application.put_env(:elixir_sense, :use_elixir_types, true)
    on_exit(fn -> Application.put_env(:elixir_sense, :use_elixir_types, original) end)
    :ok
  end

  # The hint for variable `name` read at `position`, computed in a separate
  # process so that a runaway expansion fails the test instead of hanging it.
  defp hint(code, position, name) do
    task =
      Task.async(fn ->
        metadata = Parser.parse_string(code, true, true, position)
        env = Metadata.get_env(metadata, position)
        var = Enum.find(env.vars, &(&1.name == name))
        assert var, "variable #{name} not found at #{inspect(position)}"
        ctx = TypeHints.request_context(metadata)
        TypeHints.type_hint_for_var(ctx, position, var, [])
      end)

    case Task.yield(task, 10_000) || Task.shutdown(task, :brutal_kill) do
      {:ok, result} -> result
      nil -> flunk("type hint for #{name} did not finish in 10 seconds")
    end
  end

  defp label(code, position, name) do
    case hint(code, position, name) do
      {:ok, %{full: full}} -> full
      :skip -> nil
    end
  end

  describe "spec with a recursive `when` constraint" do
    test "remote spec whose type variable refers to itself terminates" do
      code = """
      defmodule M do
        def f(code) do
          case Code.Fragment.cursor_context(code) do
            {:dot, path, hint} -> {path, hint}
            {:alias, name} -> name
            _ -> nil
          end
        end
      end
      """

      for {name, position} <- [path: {4, 29}, hint: {4, 35}] do
        assert hint(code, position, name) in [:skip] or
                 match?({:ok, %{label: _}}, hint(code, position, name))
      end

      assert label(code, {5, 25}, :name) in [nil, "list(term())", "list(integer())"]
    end

    test "local spec whose type variable refers to itself terminates" do
      code = """
      defmodule M do
        @spec t(term) :: {:leaf, integer} | {:node, tree, tree}
              when tree: {:leaf, integer} | {:node, tree, tree}
        def t(x), do: x

        def f(code) do
          case t(code) do
            {:node, l, r} -> {l, r}
            _ -> nil
          end
        end
      end
      """

      assert hint(code, {8, 25}, :l) == :skip or match?({:ok, _}, hint(code, {8, 25}, :l))
    end
  end

  test "branching type constraints share a total expansion budget" do
    assert {:tuple, 3, [atom: :branch, atom: :ok, atom: :ok]} = branching_return(1)
    # Each level doubles the number of copies of the previous definition.
    assert branching_return(14) == nil
  end

  defp branching_return(depth) do
    constraints =
      Enum.map_join(1..depth, ", ", fn i ->
        "p#{i}: {:branch, p#{i + 1}, p#{i + 1}}"
      end)

    spec = "@spec f(term()) :: p1 when #{constraints}, p#{depth + 1}: :ok"
    key = {M, :f, 1}

    env = %Binding{
      module: M,
      function: {:run, 1},
      specs: %{key => %State.SpecInfo{specs: [spec]}},
      mods_funs_to_positions: %{key => %State.ModFunInfo{params: [[:arg]], type: :def}}
    }

    Binding.expand(env, {:local_call, :f, {1, 1}, [nil]})
  end

  test "Erlang type tables and parsed returns are scoped to one hint request" do
    code = """
    defmodule M do
      def f(path) do
        result = :file.read_file(path)
        result
      end
    end
    """

    pos = {4, 5}
    metadata = Parser.parse_string(code, true, true, pos)
    ctx = TypeHints.request_context(metadata)

    var = %State.VarInfo{
      name: :result,
      version: 1,
      type: {:call, {:atom, :file}, :read_file, [nil]}
    }

    first = TypeHints.type_hint_for_var(ctx, pos, var, [])
    assert {:ok, _} = first
    assert TypeHints.type_hint_for_var(ctx, pos, var, []) == first

    keys = for {TypeHints, ref, :spec, key} <- Process.get_keys(), ref == ctx.ref, do: key
    assert {:types, :file} in keys
    assert Enum.any?(keys, &match?({:return, :file, :read_file, 1, _, _, _}, &1))

    TypeHints.discard(ctx)
    assert Enum.all?(keys, &is_nil(Process.get({TypeHints, ctx.ref, :spec, &1})))
  end

  describe "clause patterns never expose the stand-in for the matched value" do
    for {form, code, vars} <- [
          {"case",
           """
           defmodule M do
             def f(x) do
               case x do
                 {a, b} -> {a, b}
               end
             end
           end
           """, [a: {4, 18}, b: {4, 21}]},
          {"case on a call",
           """
           defmodule M do
             def f(key, list) do
               case :lists.keyfind(key, 1, list) do
                 {tag, value} -> {tag, value}
                 false -> :error
               end
             end
           end
           """, [tag: {4, 24}, value: {4, 29}]},
          {"with",
           """
           defmodule M do
             def f(x) do
               with {a, b} <- x do
                 {a, b}
               end
             end
           end
           """, [a: {4, 8}, b: {4, 11}]},
          {"catch",
           """
           defmodule M do
             def f(x) do
               try do
                 x.()
               catch
                 {a, b} -> {a, b}
               end
             end
           end
           """, [a: {6, 18}, b: {6, 21}]},
          {"receive",
           """
           defmodule M do
             def f do
               receive do
                 {a, b} -> {a, b}
               end
             end
           end
           """, [a: {4, 18}, b: {4, 21}]}
        ] do
      test "#{form}" do
        for {name, position} <- unquote(vars) do
          full = label(unquote(code), position, name)

          refute full && full =~ ~r/variable_match|__\w+__/,
                 "#{name} rendered as #{inspect(full)}"
        end
      end
    end
  end

  describe "native typing does not raise on code it cannot type" do
    # each of these used to raise inside Module.Types and log a warning
    for {name, code} <- [
          {"nested match in a clause head (Elixir 1.21 assignment tracking)",
           """
           defmodule M do
             def f({a, {y, m} = date}, whole = <<first, _::binary>>) do
               {a, y, m, date, whole, first}
             end
           end
           """},
          {"module attribute in a pattern and in a guard",
           """
           defmodule M do
             @key :k
             @keys [:a, :b]
             def f(list, map) do
               with {@key, value} <- List.keyfind(list, @key, 0) do
                 Enum.each(map, fn {k, v} when k in @keys -> {k, v, value} end)
               end
             end
           end
           """},
          {"unexpanded remote macro in a nested pattern",
           """
           defmodule M do
             def f(x) do
               case x do
                 Some.Unknown.record(a: a) -> a
                 _ -> nil
               end
             end
           end
           """}
        ] do
      test name do
        log =
          ExUnit.CaptureLog.capture_log(fn ->
            metadata = Parser.parse_string(unquote(code), true, true, {1, 1})
            ctx = TypeHints.request_context(metadata)

            for {_scope, vars} <- metadata.vars_info_per_scope_id, {_, var} <- vars do
              TypeHints.type_hint_for_var(ctx, hd(var.positions), var, [])
            end
          end)

        refute log =~ "Unable to infer"
        refute log =~ "failed:"
      end
    end
  end
end
