# Compiling to Python

Bosatsu can currently be interpreted using `tool eval`, or it can be
compiled to Python using `tool transpile`. This assumes you have
installed the Bosatsu CLI; see [Getting started](getting_started.html).

For instance, to compile all our test code into Python:
```sh
./bosatsu tool transpile --input_dir test_workspace/ python --outdir pyout
```
Then in the pyout directory we will find one Python file for each Bosatsu
package.


## Choose an evaluator

Pass `--evaluators path` after `python` to specify how to run the main
value of each package. The file maps fully qualified types to Python
functions.

```text
{
  MyLib/Work::Work[Bosatsu/Predef::String, Bosatsu/Predef::Int]: Host.run_int,
  exists e, a. MyLib/Work::Work[e, a]: Host.run
}
```

The compiler selects the last binding whose type is a subtype of any
entry. The first matching evaluator in file and declaration order wins.
Here the more specific runner comes first. Reversing the entries would
send every `Work` value to `Host.run`.
