:- module(_, [], [ciaobld(bundlehooks)]).

:- doc(title, "Bundle Hooks for Ciao-Z3").

:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(ciaobld(third_party_install), [auto_install/2, third_party_path/2]).
:- use_module(ciaobld(builder_aux), [update_file_from_clauses/3]).

% Z3 (third-party component, binary distribution; the libraries are in bin/)
:- def_third_party(z3, [
    version('5.1.0'),
    source_url('DARWINaarch64', zip('https://github.com/Z3Prover/z3/releases/download/z3-5.1.0/z3-5.1.0-arm64-osx-13.3.zip')),
    source_md5('DARWINaarch64', "1d9b15805d98d7c0722d74ae26a3c546"),
    source_url('DARWINx86_64', zip('https://github.com/Z3Prover/z3/releases/download/z3-5.1.0/z3-5.1.0-x64-osx-13.3.zip')),
    source_url('LINUXx86_64', zip('https://github.com/Z3Prover/z3/releases/download/z3-5.1.0/z3-5.1.0-x64-glibc-2.39.zip')),
    source_md5('LINUXx86_64', "d2584a23dee2937fbc4920552dcae958"),
    source_url('LINUXaarch64', zip('https://github.com/Z3Prover/z3/releases/download/z3-5.1.0/z3-5.1.0-arm64-glibc-2.38.zip')),
    build_system(prebuilt),
    libdir(bin)
]).

'$builder_hook'(prepare_build_bin) :-
    auto_install(ciao_z3, z3),
    update_file_from_clauses([
        (:- extra_compiler_opts([~atom_concat('-I', ~third_party_path(includedir))])),
        (:- use_foreign_library_dir([~third_party_path(libdir)])),
        (:- use_foreign_library([z3]))
      ], ~bundle_path(ciao_z3, 'src/ciao_z3_config_auto.pl'), _).

'$builder_hook'(lib('src')).

% ---------------------------------------------------------------------------
% Run tests

:- use_module(ciaobld(ciaoc_aux), [runtests_dir/3]).

'$builder_hook'(test) :- !,
    % TODO: check output programmatically
    runtests_dir(ciao_z3, 'tests', [rtc_entry, dump_output]).
