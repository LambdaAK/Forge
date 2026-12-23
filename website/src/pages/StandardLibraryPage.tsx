import { Link } from 'react-router-dom';
import CodeBlock from '../components/CodeBlock';
import DocsLayout from '../components/DocsLayout';

const sampleProgram = `let () = println (int_to_str (str_length "hello"))
let () = println ("hello" ^ " world")
let () = println (str_slice "hello" 1 3)

let xs = [10, 20, 30]
let () = println (int_to_str (list_length xs))
let () = println (int_to_str (list_head xs))
let () = println (int_to_str (list_nth xs 2))

let evens = filter (fn x -> x % 2 == 0) [1, 2, 3, 4, 5, 6]
let total = reduce_left (+) 0 evens
let () = println (int_to_str total)`;

const runProgram = `cat > programs/stdlib_demo.forge <<'FORGE'
let () = println (int_to_str (str_length "hello"))
let () = println ("hello" ^ " world")
let () = println (str_slice "hello" 1 3)
let xs = [10, 20, 30]
let () = println (int_to_str (list_length xs))
let () = println (int_to_str (list_head xs))
let () = println (int_to_str (list_nth xs 2))
let evens = filter (fn x -> x % 2 == 0) [1, 2, 3, 4, 5, 6]
let total = reduce_left (+) 0 evens
let () = println (int_to_str total)
FORGE

docker run --rm -v "$PWD":/work -w /work forge:local run /work/programs/stdlib_demo.forge`;

function StandardLibraryPage() {
  return (
    <DocsLayout>
      <div className="page-intro">
        <h1 className="page-title">Standard Library</h1>
        <p className="lead">
          Forge loads a standard prelude that brings core data types, traits,
          and utility functions into scope.
        </p>
      </div>

      <h2>Prelude Behavior</h2>
      <ul>
        <li>Interpreter and compiler prepend the prelude source to user programs.</li>
        <li>REPL loads the prelude once at startup.</li>
        <li>
          Prelude provides canonical list/option style data definitions and
          trait instances.
        </li>
      </ul>

      <h2>Built-in Function Families</h2>
      <div className="table-scroll">
        <table className="info-table">
          <thead>
            <tr>
              <th>Category</th>
              <th>Functions</th>
            </tr>
          </thead>
          <tbody>
            <tr>
              <td>I/O</td>
              <td>
                <code className="inline-code">print</code>,{' '}
                <code className="inline-code">println</code>,{' '}
                <code className="inline-code">read_line</code>,{' '}
                <code className="inline-code">read_lines</code>,{' '}
                <code className="inline-code">read_file</code>,{' '}
                <code className="inline-code">write_file</code>,{' '}
                <code className="inline-code">append_file</code>,{' '}
                <code className="inline-code">run_command</code>,{' '}
                <code className="inline-code">args</code>,{' '}
                <code className="inline-code">exit</code>
              </td>
            </tr>
            <tr>
              <td>Type conversion</td>
              <td>
                <code className="inline-code">int_to_str</code>,{' '}
                <code className="inline-code">int_to_float</code>,{' '}
                <code className="inline-code">float_to_int</code>,{' '}
                <code className="inline-code">string_to_list</code>
              </td>
            </tr>
            <tr>
              <td>Strings</td>
              <td>
                <code className="inline-code">str_length</code>,{' '}
                <code className="inline-code">str_slice</code>,{' '}
                <code className="inline-code">split</code>,{' '}
                <code className="inline-code">join</code>,{' '}
                <code className="inline-code">words</code>,{' '}
                <code className="inline-code">lines</code>,{' '}
                <code className="inline-code">trim</code>,{' '}
                <code className="inline-code">replace</code>,{' '}
                <code className="inline-code">str_contains</code>,{' '}
                <code className="inline-code">str_find</code>
              </td>
            </tr>
            <tr>
              <td>Lists</td>
              <td>
                <code className="inline-code">list_length</code>,{' '}
                <code className="inline-code">list_head</code>,{' '}
                <code className="inline-code">list_tail</code>,{' '}
                <code className="inline-code">list_nth</code>,{' '}
                <code className="inline-code">reverse</code>,{' '}
                <code className="inline-code">sort</code>,{' '}
                <code className="inline-code">sort_by</code>,{' '}
                <code className="inline-code">sum</code>,{' '}
                <code className="inline-code">zip</code>,{' '}
                <code className="inline-code">take</code>,{' '}
                <code className="inline-code">drop</code>,{' '}
                <code className="inline-code">find</code>,{' '}
                <code className="inline-code">contains</code>,{' '}
                <code className="inline-code">for_each</code>
              </td>
            </tr>
            <tr>
              <td>Maps</td>
              <td>
                <code className="inline-code">Map.empty</code>,{' '}
                <code className="inline-code">Map.from_list</code>,{' '}
                <code className="inline-code">Map.get</code>,{' '}
                <code className="inline-code">Map.insert</code>,{' '}
                <code className="inline-code">Map.remove</code>,{' '}
                <code className="inline-code">Map.update</code>,{' '}
                <code className="inline-code">Map.to_list</code>
              </td>
            </tr>
            <tr>
              <td>Arrays</td>
              <td>
                <code className="inline-code">Array.make</code>,{' '}
                <code className="inline-code">Array.init</code>,{' '}
                <code className="inline-code">Array.from_list</code>,{' '}
                <code className="inline-code">Array.length</code>,{' '}
                <code className="inline-code">Array.get</code>,{' '}
                <code className="inline-code">Array.set</code>,{' '}
                <code className="inline-code">Array.map</code>,{' '}
                <code className="inline-code">Array.fold</code>,{' '}
                <code className="inline-code">Array.to_list</code>,{' '}
                <code className="inline-code">Array.sort</code>
              </td>
            </tr>
            <tr>
              <td>Sets</td>
              <td>
                <code className="inline-code">Set.from_list</code>,{' '}
                <code className="inline-code">Set.has</code>,{' '}
                <code className="inline-code">Set.insert</code>,{' '}
                <code className="inline-code">Set.remove</code>,{' '}
                <code className="inline-code">Set.union</code>,{' '}
                <code className="inline-code">Set.intersection</code>,{' '}
                <code className="inline-code">Set.difference</code>,{' '}
                <code className="inline-code">Set.to_list</code>
              </td>
            </tr>
            <tr>
              <td>Random numbers</td>
              <td>
                <code className="inline-code">Random.int</code>,{' '}
                <code className="inline-code">Random.float</code>,{' '}
                <code className="inline-code">Random.choice</code>,{' '}
                <code className="inline-code">Random.shuffle</code>,{' '}
                <code className="inline-code">Random.seed</code>
              </td>
            </tr>
            <tr>
              <td>System</td>
              <td>
                <code className="inline-code">get_env</code>,{' '}
                <code className="inline-code">list_dir</code>,{' '}
                <code className="inline-code">now</code>
              </td>
            </tr>
            <tr>
              <td>Tuples</td>
              <td>
                <code className="inline-code">tuple_fst</code>,{' '}
                <code className="inline-code">tuple_snd</code>
              </td>
            </tr>
            <tr>
              <td>Higher-order</td>
              <td>
                <code className="inline-code">map</code>,{' '}
                <code className="inline-code">filter</code>,{' '}
                <code className="inline-code">reduce_left</code>,{' '}
                <code className="inline-code">reduce_right</code>,{' '}
                <code className="inline-code">not</code>
              </td>
            </tr>
          </tbody>
        </table>
      </div>

      <h2>Example: Built-ins in One Program</h2>
      <CodeBlock code={sampleProgram} />

      <h2>Run It</h2>
      <p>
        From the repo root, build the image once (
        <code className="inline-code">docker build -t forge:local .</code>), then
        use the command below (same pattern as the{' '}
        <Link to="/docs/quickstart/">Quickstart</Link>).
      </p>
      <CodeBlock code={runProgram} language="plain" />
    </DocsLayout>
  );
}

export default StandardLibraryPage;
