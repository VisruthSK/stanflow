# stanflow: quick tour

`stanflow` is a lightweight metapackage that sets up a Stan-based
Bayesian workflow. It attaches a core toolkit for model analysis
(`posterior`, `loo`, `projpred`, `bayesplot`, `shinystan`) and helps you
install/configure Stan interfaces (`cmdstanr`, `rstan`, `brms`,
`rstanarm`).

## Attach `stanflow`

``` r

library(stanflow)
#> ── Attaching Stan processing packages ──────────────────────── stanflow 0.2.0 ──
#> ✔ bayesplot 1.17.0     ✔ projpred  3.1.0 
#> ✔ loo       2.10.1     ✔ shinystan 2.7.0 
#> ✔ posterior 1.8.1
#> ── Available Stan interfaces ────────────────────────────── setup_interface() ──
#> • brms     2.24.1     • rstan    2.39.1
#> • cmdstanr 1.0.0      • rstanarm 2.32.2
#> ── Conflicts ─────────────────────────────────────────── stanflow_conflicts() ──
#> ✖ posterior::gpdfit() masks loo::gpdfit()
#> ✖ posterior::rhat()   masks bayesplot::rhat()
#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors
stan_logo()
#>            G08GLG80G           
#>         G80LLLLLLLLL08G        
#>     G08GLLLLLLLLLLLLLLLG80G    
#>  G80LLLLLLLLLLLLLLCG08@@@@@@8G 
#> 8LLLLLLLLLLLC8@@@@@@@@@@@@@@@@@
#> 8LLLLLLLLL8@@@@@@@@@@@@@@800GC8
#> 8LLLLLLLL8@@@@80GCLLLLLLLLLLLL8
#> 8LLLLLLLGtiiiitfLLLLLLLLLLLLLL8
#> 8LLLLLLLfiiiiiiiii1fLLLLLLLLLL8
#> 8LLLLLLLLLLLLftiiiiiifLLLLLLLL8
#> 8LLLLLLLLLLLLLLLLLLLGLLLLLLLLL8
#> 8LLLLLLLLLLLLLG0@@0CLLLLLLLLLL8
#> 8LLLLCG0880GCLLLLLLLLLLLLLLLLL8
#>  G80LLLLLLLLLLLLLLLLLLLLGCG08G 
#>     G08GLLLLLLLLLLLLCGCG80G    
#>         G80LLLLLLLCL08G        
#>            G08GLG80G
```

Startup messages list attached packages and any namespace clashes. You
can re-print that status later with
[`flow_check()`](https://stanflow.visruth.com/reference/flow_check.md),
or just the namespace conflicts with
[`stanflow_conflicts()`](https://stanflow.visruth.com/reference/stanflow_conflicts.md).

``` r

flow_check()
#> ── Attaching Stan processing packages ──────────────────────── stanflow 0.2.0 ──
#> ✔ bayesplot 1.17.0     ✔ projpred  3.1.0 
#> ✔ loo       2.10.1     ✔ shinystan 2.7.0 
#> ✔ posterior 1.8.1      
#> ── Available Stan interfaces ────────────────────────────── setup_interface() ──
#> • brms     2.24.1     • rstan    2.39.1
#> • cmdstanr 1.0.0      • rstanarm 2.32.2
#> ── Conflicts ─────────────────────────────────────────── stanflow_conflicts() ──
#> ✖ posterior::gpdfit() masks loo::gpdfit()
#> ✖ posterior::rhat()   masks bayesplot::rhat()
#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors
stanflow_conflicts()
#> ── Conflicts ─────────────────────────────────────────── stanflow_conflicts() ──
#> ✖ posterior::gpdfit() masks loo::gpdfit()
#> ✖ posterior::rhat()   masks bayesplot::rhat()
#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors
```

## Keep the flow fresh

Check whether your Stan workflow packages are up to date (stable
releases by default, or dev builds with `dev = TRUE`). Set `recursive`
to check the full dependency closure.

``` r

stanflow_update(recursive = TRUE)
```

You can also check if stanflow’s direct dependencies are up to date
using
[`flow_check()`](https://stanflow.visruth.com/reference/flow_check.md).

``` r

flow_check(check_updates = TRUE)
```

## Choose interface backends

Use
[`setup_interface()`](https://stanflow.visruth.com/reference/setup_interface.md)
to install (if needed), attach, and configure interfaces. This example
prefers the `cmdstanr` backend for `brms`. Running this command will
attach both packages and ensure that `brms` calls rely on `cmdstanr` by
default.

``` r

setup_interface(
  interface = "brms",
  brms_backend = "cmdstanr",
  cores = 2,
  quiet = TRUE, # only silences R output
  force = TRUE # only required for non-interactive usage
)
#> * Latest CmdStan release is v2.40.0
#> * Installing CmdStan v2.40.0 in /home/runner/.cmdstan/cmdstan-2.40.0
#> * Downloading cmdstan-2.40.0.tar.gz from GitHub...
#> * Download complete
#> * Unpacking archive...
#> * Building CmdStan binaries...
#> ar: creating stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_nvecserial.a
#> ar: creating stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_cvodes.a
#> ar: creating stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_idas.a
#> ar: creating stan/lib/stan_math/lib/sundials_6.1.1/lib/libsundials_kinsol.a
#> /home/runner/.cmdstan/cmdstan-2.40.0/stan/lib/stan_math/lib/tbb_2020.3/build/Makefile.tbb:28: CONFIG: cfg=release arch=intel64 compiler=gcc target=linux runtime=cc15.2.0_libc2.43_kernel7.0.0
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_rw_mutex.h:22,
#>                  from ../tbb_2020.3/include/tbb/concurrent_hash_map.h:30,
#>                  from ../tbb_2020.3/src/tbb/concurrent_hash_map.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/concurrent_hash_map.h:347:23: warning: ‘template<class _Category, class _Tp, class _Distance, class _Pointer, class _Reference> struct std::iterator’ is deprecated [-Wdeprecated-declarations]
#>   347 |         : public std::iterator<std::forward_iterator_tag,Value>
#>       |                       ^~~~~~~~
#> In file included from /usr/include/c++/15/bits/stl_construct.h:61,
#>                  from /usr/include/c++/15/bits/stl_tempbuf.h:61,
#>                  from /usr/include/c++/15/memory:68,
#>                  from ../tbb_2020.3/include/tbb/tbb_stddef.h:452,
#>                  from ../tbb_2020.3/include/tbb/concurrent_hash_map.h:23:
#> /usr/include/c++/15/bits/stl_iterator_base_types.h:129:34: note: declared here
#>   129 |     struct _GLIBCXX17_DEPRECATED iterator
#>       |                                  ^~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::interface5::internal::hash_map_base::bucket*]’:
#> ../tbb_2020.3/include/tbb/concurrent_hash_map.h:294:31:   required from here
#>   294 |                   && as_atomic(my_table[new_seg]).compare_and_swap(is_allocating, NULL) == NULL )
#>       |                      ~~~~~~~~~^~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::interface5::internal::hash_map_base::bucket*’ to ‘tbb::atomic<tbb::interface5::internal::hash_map_base::bucket*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::interface5::internal::hash_map_base::bucket]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/internal/_concurrent_queue_impl.h:26,
#>                  from ../tbb_2020.3/src/tbb/concurrent_queue.cpp:22:
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/internal/../atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/_concurrent_queue_impl.h:749:21: warning: ‘template<class _Category, class _Tp, class _Distance, class _Pointer, class _Reference> struct std::iterator’ is deprecated [-Wdeprecated-declarations]
#>   749 |         public std::iterator<std::forward_iterator_tag,Value> {
#>       |                     ^~~~~~~~
#> In file included from /usr/include/c++/15/bits/stl_construct.h:61,
#>                  from /usr/include/c++/15/bits/stl_tempbuf.h:61,
#>                  from /usr/include/c++/15/memory:68,
#>                  from ../tbb_2020.3/include/tbb/tbb_stddef.h:452,
#>                  from ../tbb_2020.3/src/tbb/concurrent_queue.cpp:17:
#> /usr/include/c++/15/bits/stl_iterator_base_types.h:129:34: note: declared here
#>   129 |     struct _GLIBCXX17_DEPRECATED iterator
#>       |                                  ^~~~~~~~
#> ../tbb_2020.3/include/tbb/internal/_concurrent_queue_impl.h:1013:21: warning: ‘template<class _Category, class _Tp, class _Distance, class _Pointer, class _Reference> struct std::iterator’ is deprecated [-Wdeprecated-declarations]
#>  1013 |         public std::iterator<std::forward_iterator_tag,Value> {
#>       |                     ^~~~~~~~
#> /usr/include/c++/15/bits/stl_iterator_base_types.h:129:34: note: declared here
#>   129 |     struct _GLIBCXX17_DEPRECATED iterator
#>       |                                  ^~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/concurrent_vector.h:25,
#>                  from ../tbb_2020.3/src/tbb/concurrent_vector.cpp:23:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/dynamic_link.cpp:53:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/cache_aligned_allocator.cpp:21:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/pipeline.h:23,
#>                  from ../tbb_2020.3/src/tbb/pipeline.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/queuing_mutex.h:24,
#>                  from ../tbb_2020.3/src/tbb/queuing_mutex.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/queuing_rw_mutex.h:24,
#>                  from ../tbb_2020.3/src/tbb/queuing_rw_mutex.cpp:21:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = unsigned char]’:
#> ../tbb_2020.3/src/tbb/queuing_rw_mutex.cpp:52:21:   required from here
#>    52 |     return as_atomic(my_internal_lock).compare_and_swap<tbb::acquire>(ACQUIRED,RELEASED) == RELEASED;
#>       |            ~~~~~~~~~^~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘unsigned char’ to ‘tbb::atomic<unsigned char>&’ does not use ‘constexpr tbb::atomic<unsigned char>::atomic(unsigned char)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_thread.h:56,
#>                  from ../tbb_2020.3/include/tbb/reader_writer_lock.h:34,
#>                  from ../tbb_2020.3/src/tbb/reader_writer_lock.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/include/tbb/tbb_thread.h:265:29:   required from here
#>   265 |             return as_atomic(location.my_id).compare_and_swap(value.my_id, comparand.my_id);
#>       |                    ~~~~~~~~~^~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_rw_mutex.h:22,
#>                  from ../tbb_2020.3/src/tbb/spin_rw_mutex.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = volatile long int]’:
#> ../tbb_2020.3/src/tbb/spin_rw_mutex.cpp:33:36:   required from ‘T tbb::CAS(volatile T&, T, T) [with T = long int]’
#>    33 |     return tbb::internal::as_atomic(addr).compare_and_swap( newv, oldv );
#>       |            ~~~~~~~~~~~~~~~~~~~~~~~~^~~~~~
#> ../tbb_2020.3/src/tbb/spin_rw_mutex.cpp:43:20:   required from here
#>    43 |             if( CAS(state, WRITER, s)==s )
#>       |                 ~~~^~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘volatile long int’ to ‘tbb::atomic<volatile long int>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = volatile long int]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_rw_mutex.h:22,
#>                  from ../tbb_2020.3/src/tbb/x86_rtm_rw_mutex.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_mutex.h:28,
#>                  from ../tbb_2020.3/src/tbb/spin_mutex.cpp:18:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#> 
#>  | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~
#> ~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_thread.h:56,
#>                  from ../tbb_2020.3/include/tbb/critical_section.h:42,
#>                  from ../tbb_2020.3/src/tbb/critical_section.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/include/tbb/tbb_thread.h:265:29:   required from here
#>   265 |             return as_atomic(location.my_id).compare_and_swap(value.my_id, comparand.my_id);
#>       |                    ~~~~~~~~~^~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/mutex.h:43,
#>                  from ../tbb_2020.3/src/tbb/mutex.cpp:20:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/recursive_mutex.h:43,
#>                  from ../tbb_2020.3/src/tbb/recursive_mutex.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/compat/../tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/compat/../mutex.h:43,
#>                  from ../tbb_2020.3/include/tbb/compat/condition_variable:71,
#>                  from ../tbb_2020.3/src/tbb/condition_variable.cpp:18:
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/include/tbb/compat/../tbb_thread.h:265:29:   required from here
#>   265 |             return as_atomic(location.my_id).compare_and_swap(value.my_id, comparand.my_id);
#>       |                    ~~~~~~~~~^~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/compat/../atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/tbb_thread.cpp:21:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/include/tbb/tbb_thread.h:265:29:   required from here
#>   265 |             return as_atomic(location.my_id).compare_and_swap(value.my_id, comparand.my_id);
#>       |                    ~~~~~~~~~^~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/concurrent_monitor.h:21,
#>                  from ../tbb_2020.3/src/tbb/concurrent_monitor.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/semaphore.h:20,
#>                  from ../tbb_2020.3/src/tbb/semaphore.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/../rml/server/thread_monitor.h:39,
#>                  from ../tbb_2020.3/src/tbb/private_server.cpp:18:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/tbb_misc_ex.cpp:20:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#> 
#>  | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       |
#> ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/task.cpp:18:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:43
#> 7:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/scheduler.h:20,
#>                  from ../tbb_2020.3/src/tbb/task_group_context.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task_group_context::kind_type]’:
#> ../tbb_2020.3/src/tbb/task_group_context.cpp:171:37:   required from here
#>   171 |             if ( internal::as_atomic(my_kind).fetch_and_store(dying) == detached ) {
#>       |                  ~~~~~~~~~~~~~~~~~~~^~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task_group_context::kind_type’ to ‘tbb::atomic<tbb::task_group_context::kind_type>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = tbb::task_group_context::kind_type]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/src/tbb/task_group_context.cpp:401:48:   required from here
#>   401 |     if ( my_cancellation_requested || as_atomic(my_cancellation_requested).compare_and_swap(1, 0) ) {
#>       |                                       ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/governor.h:23,
#>                  from ../tbb_2020.3/src/tbb/governor.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/market.h:22,
#>                  from ../tbb_2020.3/src/tbb/market.cpp:20:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = unsigned int]’:
#> ../tbb_2020.3/src/tbb/market.cpp:118:36:   required from here
#>   118 |                 internal::as_atomic(m->my_workers_soft_limit_to_report).
#>       |                 ~~~~~~~~~~~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘unsigned int’ to ‘tbb::atomic<unsigned int>&’ does not use ‘constexpr tbb::atomic<unsigned int>::atomic(unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = int]’:
#> ../tbb_2020.3/src/tbb/market.cpp:451:18:   required from here
#>   451 |     if( as_atomic(my_total_demand) <= 0 )
#>       |         ~~~~~~~~~^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘int’ to ‘tbb::atomic<int>&’ does not use ‘constexpr tbb::atomic<int>::atomic(int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = arena*]’:
#> ../tbb_2020.3/src/tbb/market.cpp:467:22:   required from here
#>   467 |             as_atomic(pl.next_arena) = a; // a subject for innocent data race under the reader lock
#>       |             ~~~~~~~~~^~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::arena*’ to ‘tbb::atomic<tbb::internal::arena*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::arena]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long unsigned int]’:
#> ../tbb_2020.3/src/tbb/market.cpp:722:14:   required from here
#>   722 |     as_atomic( a.my_reload_epoch )
#> .fetch_and_increment<tbb::release>(); // TODO: synch with global reload epoch in order to optimize usage of local reload epoch
#>       |     ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long unsigned int’ to ‘tbb::atomic<long unsigned int>&’ does not use ‘constexpr tbb::atomic<long unsigned int>::atomic(long unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/scheduler.h:20,
#>                  from ../tbb_2020.3/src/tbb/arena.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = generic_scheduler*]’:
#> ../tbb_2020.3/src/tbb/arena.cpp:112:30:   required from here
#>   112 |     return !slot && as_atomic( slot ).compare_and_swap( &s, NULL ) == NULL;
#>       |                     ~~~~~~~~~^~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::generic_scheduler*’ to ‘tbb::atomic<tbb::internal::generic_scheduler*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::generic_scheduler]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task*]’:
#> ../tbb_2020.3/src/tbb/arena.cpp:418:24:   required from here
#>   418 |     } while ( as_atomic(my_orphaned_tasks).compare_and_swap(s.my_offloaded_tasks, orphans) != orphans );
#>       |               ~~~~~~~~~^~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task*’ to ‘tbb::atomic<tbb::task*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::task]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = arena*]’:
#> ../tbb_2020.3/src/tbb/arena.cpp:884:17:   required from here
#>   884 |     if(as_atomic(my_arena).compare_and_swap(new_arena, NULL) != NULL) {
#>       |        ~~~~~~~~~^~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::arena*’ to ‘tbb::atomic<tbb::internal::arena*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::arena]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task_group_context*]’:
#> ../tbb_2020.3/src/tbb/arena.cpp:900:18:   required from here
#>   900 |         as_atomic(my_context) = new_arena->my_default_ctx;
#>       |         ~~~~~~~~~^~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task_group_context*’ to ‘tbb::atomic<tbb::task_group_context*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::task_group_context]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = unsigned int]’:
#> ../tbb_2020.3/src/tbb/arena.h:487:23:   required from ‘void tbb::internal::arena::advertise_new_work() [with new_work_type work_type = tbb::internal::arena::work_enqueued]’
#>   487 |         if ( as_atomic(my_market->my_num_workers_soft_limit) == 0 && as_atomic(my_global_concurrency_mode) == false )
#>       |              ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/arena.cpp:441:42:   required from here
#>   441 |         advertise_new_work<work_enqueued>();
#>       |         ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘unsigned int’ to ‘tbb::atomic<unsigned int>&’ does not use ‘constexpr tbb::atomic<unsigned int>::atomic(unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = bool]’:
#> ../tbb_2020.3/src/tbb/arena.h:487:79:   required from ‘void tbb::internal::arena::advertise_new_work() [with new_work_type work_type = tbb::internal::arena::work_enqueued]’
#>   487 |         if ( as_atomic(my_market->my_num_workers_soft_limit) == 0 && as_atomic(my_global_concurrency_mode) == false )
#>       |                                                                      ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/arena.cpp:441:42:   required from here
#>   441 |         advertise_new_work<work_enqueued>();
#>       |         ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘bool’ to ‘tbb::atomic<bool>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = bool]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/scheduler.h:20,
#>                  from ../tbb_2020.3/src/tbb/custom_scheduler.h:20,
#>                  from ../tbb_2020.3/src/tbb/scheduler.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task_group_context::kind_type]’:
#> ../tbb_2020.3/src/tbb/scheduler.cpp:274:37:   required from here
#>   274 |             if ( internal::as_atomic(ctx.my_kind).fetch_and_store(task_group_context::detached) == task_group_context::dying )
#>       |                  ~~~~~~~~~~~~~~~~~~~^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task_group_context::kind_type’ to ‘tbb::atomic<tbb::task_group_context::kind_type>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = tbb::task_group_context::kind_type]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task*]’:
#> ../tbb_2020.3/src/tbb/scheduler.cpp:423:22:   required from here
#>   423 |         if( as_atomic(s.my_return_list).compare_and_swap(&t, old )==old ) {
#>       |             ~~~~~~~~~^~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task*’ to ‘tbb::atomic<tbb::task*>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::task]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = tbb::task**]’:
#> ../tbb_2020.3/src/tbb/scheduler.cpp:506:22:   required from here
#>   506 |             as_atomic(my_arena_slot->task_pool).compare_and_swap(LockedTaskPool, my_arena_slot->task_pool_ptr ) == my_arena_slot->task_pool_ptr )
#>       |             ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::task**’ to ‘tbb::atomic<tbb::task**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::task*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~
#> ~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = unsigned int]’:
#> ../tbb_2020.3/src/tbb/arena.h:487:23:   required from ‘void tbb::internal::arena::advertise_new_work() [with new_work_type work_type = tbb::internal::arena::work_spawned]’
#>   487 |         if ( as_atomic(my_market->my_num_workers_soft_limit) == 0 && as_atomic(my_global_concurrency_mode) == false )
#>       |              ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/scheduler.cpp:716:54:   required from here
#>   716 |     my_arena->advertise_new_work<arena::work_spawned>();
#>       |     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘unsigned int’ to ‘tbb::atomic<unsigned int>&’ does not use ‘constexpr tbb::atomic<unsigned int>::atomic(unsigned int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = bool]’:
#> ../tbb_2020.3/src/tbb/arena.h:487:79:   required from ‘void tbb::internal::arena::advertise_new_work() [with new_work_type work_type = tbb::internal::arena::work_spawned]’
#>   487 |         if ( as_atomic(my_market->my_num_workers_soft_limit) == 0 && as_atomic(my_global_concurrency_mode) == false )
#>       |                                                                      ~~~~~~~~~^~~~~~~~~~~~~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/scheduler.cpp:716:54:   required from here
#>   716 |     my_arena->advertise_new_work<arena::work_spawned>();
#>       |     ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘bool’ to ‘tbb::atomic<bool>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = bool]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = long int]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:68:27:   required from ‘tbb::task* tbb::internal::task_proxy::extract_task() [with long int from_bit = 1]’
#>    68 |             if ( as_atomic(task_and_tag).compare_and_swap(cleaner_bit, tat) == tat ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~~~~
#> ../tbb_2020.3/src/tbb/scheduler.cpp:987:57:   required from here
#>   987 |     if ( task *t = tp.extract_task<task_proxy::pool_bit>() ) {
#>       |                    ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~^~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘long int’ to ‘tbb::atomic<long int>&’ does not use ‘constexpr tbb::atomic<long int>::atomic(long int)’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/tbb/scheduler_common.h:39,
#>                  from ../tbb_2020.3/src/tbb/observer_proxy.h:22,
#>                  from ../tbb_2020.3/src/tbb/observer_proxy.cpp:21:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = task_proxy**]’:
#> ../tbb_2020.3/src/tbb/mailbox.h:125:27:   required from here
#>   125 |             if ( as_atomic( my_last ).compare_and_swap( prev_ptr, &curr->next_in_mailbox ) == &curr->next_in_mailbox ) {
#>       |                  ~~~~~~~~~^~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘tbb::internal::task_proxy**’ to ‘tbb::atomic<tbb::internal::task_proxy**>&’ does not use ‘constexpr tbb::atomic<T*>::atomic(T*) [with T = tbb::internal::task_proxy*]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_main.h:20,
#>                  from ../tbb_2020.3/src/tbb/tbb_main.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/old/concurrent_vector_v2.h:21,
#>                  from ../tbb_2020.3/src/old/concurrent_vector_v2.cpp:17:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/spin_mutex.h:28,
#>                  from ../tbb_2020.3/src/old/concurrent_queue_v2.cpp:19:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/old/spin_rw_mutex_v2.cpp:20:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h: In instantiation of ‘tbb::atomic<T>& tbb::internal::as_atomic(T&) [with T = volatile long unsigned int]’:
#> ../tbb_2020.3/src/old/spin_rw_mutex_v2.cpp:27:21:   required from here
#>    27 |     return as_atomic(addr).compare_and_swap(newv, oldv) == oldv;
#>       |            ~~~~~~~~~^~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:573:12: warning: casting ‘volatile long unsigned int’ to ‘tbb::atomic<volatile long unsigned int>&’ does not use ‘constexpr tbb::atomic<T>::atomic(T) [with T = volatile long unsigned int]’ [-Wcast-user-defined]
#>   573 |     return (atomic<T>&)t;
#>       |            ^~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/include/tbb/tbb_profiling.h:123,
#>                  from ../tbb_2020.3/include/tbb/task.h:36,
#>                  from ../tbb_2020.3/src/old/task_v2.cpp:25:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       |
#>  ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> In file included from ../tbb_2020.3/src/tbb/tbb_misc.h:22,
#>                  from ../tbb_2020.3/src/tbb/tbb_misc.cpp:24:
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   422 |     constexpr atomic<T>(const atomic<T>& rhs): internal::atomic_impl<T>(rhs) {}
#>       |                        ^
#> ../tbb_2020.3/include/tbb/atomic.h:422:24: note: remove the ‘< >’
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:454:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   454 | __TBB_DECL_ATOMIC(__TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:455:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   455 | __TBB_DECL_ATOMIC(unsigned __TBB_LONG_LONG)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:459:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   459 | __TBB_DECL_ATOMIC(long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATO
#> MIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:460:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   460 | __TBB_DECL_ATOMIC(unsigned long)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:491:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   491 | __TBB_DECL_ATOMIC(unsigned)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:492:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   492 | __TBB_DECL_ATOMIC(int)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~
#> ~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:495:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   495 | __TBB_DECL_ATOMIC(unsigned short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:496:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   496 | __TBB_DECL_ATOMIC(short)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:497:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   497 | __TBB_DECL_ATOMIC(char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:498:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   498 | __TBB_DECL_ATOMIC(signed char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:499:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   499 | __TBB_DECL_ATOMIC(unsigned char)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: warning: template-id not allowed for constructor in C++20 [-Wtemplate-id-cdtor]
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wcha
#> r_t)
#>       | ^~~~~~~~~~~~~~~~~
#> ../tbb_2020.3/include/tbb/atomic.h:437:32: note: remove the ‘< >’
#>   437 |             constexpr atomic<T>(const atomic<T>& rhs):                                              \
#>       |                                ^
#> ../tbb_2020.3/include/tbb/atomic.h:502:1: note: in expansion of macro ‘__TBB_DECL_ATOMIC’
#>   502 | __TBB_DECL_ATOMIC(wchar_t)
#>       | ^~~~~~~~~~~~~~~~~
#> cc1plus: note: unrecognized command-line option ‘-Wno-unknown-warning-option’ may have been intended to silence earlier diagnostics
#> * Finished installing CmdStan to /home/runner/.cmdstan/cmdstan-2.40.0
#> CmdStan path set to: /home/runner/.cmdstan/cmdstan-2.40.0
flow_check()
#> ── Attaching Stan processing packages ──────────────────────── stanflow 0.2.0 ──
#> ✔ bayesplot 1.17.0     ✔ projpred  3.1.0 
#> ✔ loo       2.10.1     ✔ shinystan 2.7.0 
#> ✔ posterior 1.8.1      
#> ── Available Stan interfaces ────────────────────────────── setup_interface() ──
#> ✔ brms     2.24.1     • rstan    2.39.1
#> ✔ cmdstanr 1.0.0      • rstanarm 2.32.2
#> ── Conflicts ─────────────────────────────────────────── stanflow_conflicts() ──
#> ✖ brms::ar()          masks stats::ar()
#> ✖ brms::do_call()     masks projpred::do_call()
#> ✖ posterior::gpdfit() masks loo::gpdfit()
#> ✖ brms::rhat()        masks posterior::rhat(), bayesplot::rhat()
#> ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors
```

If you prefer `RStan`, you could load it alongside `brms`.

``` r

setup_interface(
  interface = c("rstan", "brms"),
  cores = 2,
  quiet = TRUE
)
```

You can setup as many interfaces you’d like:

``` r

setup_interface(
  interface = c("rstan", "rstanarm", "brms", "cmdstanr"),
  brms_backend = "cmdstanr",
  cores = 2,
  quiet = TRUE
)
```

## A tiny workflow

With the core packages attached, you can generate, summarise, and
visualise draws immediately.

``` r

set.seed(0)
draws <- as_draws_df(
  matrix(rnorm(4000), ncol = 1, dimnames = list(NULL, "theta"))
)
summarise_draws(draws, mean, sd, rhat, ess_bulk)
#> # A tibble: 1 × 5
#>   variable    mean    sd  rhat ess_bulk
#>   <chr>      <dbl> <dbl> <dbl>    <dbl>
#> 1 theta    0.00750 0.990  1.00    4038.
mcmc_hist(draws, pars = "theta")
#> `stat_bin()` using `bins = 30`. Pick better value `binwidth`.
```

![](stanflow_files/figure-html/unnamed-chunk-9-1.png)

``` r

log_lik <- matrix(rnorm(4000 * 10, -1, 0.2), ncol = 10)
loo(log_lik)
#> 
#> Computed from 4000 by 10 log-likelihood matrix.
#> 
#>          Estimate  SE
#> elpd_loo    -10.2 0.0
#> p_loo         0.4 0.0
#> looic        20.4 0.0
#> ------
#> MCSE of elpd_loo is 0.0.
#> MCSE and ESS estimates assume independent draws (r_eff=1).
#> 
#> All Pareto k estimates are good (k < 0.7).
#> See help('pareto-k-diagnostic') for details.
```

## Painless citations

Once you’ve finished your analysis and need to cite the Stan software
you used, simply run
[`stan_cite()`](https://stanflow.visruth.com/reference/stan_cite.md) on
your project/files to quickly generate an appropriate BibTeX or
bibentry.

``` r

start <- Sys.time()
citations <- stan_cite("stanflow.qmd")
#> ℹ Searching '/home/runner/work/stanflow/stanflow/vignettes/stanflow.qmd'
Sys.time() - start
#> Time difference of 0.1150403 secs
citations
#> @Manual{bayesplot,
#>   title = {Plotting for Bayesian Models},
#>   author = {Jonah Gabry and Tristan Mahr},
#>   year = {2026},
#>   note = {R package version 1.17.0, https://discourse.mc-stan.org},
#>   url = {https://mc-stan.org/bayesplot/},
#> }
#> 
#> @Article{gabry-2019-vis,
#>   title = {Visualization in Bayesian workflow},
#>   author = {Jonah Gabry and Daniel Simpson and Aki Vehtari and Michael Betancourt and Andrew Gelman},
#>   journal = {J. R. Stat. Soc. A},
#>   year = {2019},
#>   volume = {182},
#>   pages = {389--402},
#>   doi = {10.1111/rssa.12378},
#> }
#> 
#> @Manual{loo,
#>   title = {Efficient Leave-One-Out Cross-Validation and WAIC for Bayesian
#> Models},
#>   author = {Aki Vehtari and Jonah Gabry and Måns Magnusson and Yuling Yao and Paul-Christian Bürkner and Topi Paananen and Andrew Gelman},
#>   year = {2026},
#>   note = {R package version 2.10.1, https://discourse.mc-stan.org},
#>   url = {https://mc-stan.org/loo/},
#> }
#> 
#> @Manual{posterior,
#>   title = {Tools for Working with Posterior Distributions},
#>   author = {Paul-Christian Bürkner and Jonah Gabry and Matthew Kay and Aki Vehtari},
#>   year = {2026},
#>   note = {R package version 1.8.1, https://discourse.mc-stan.org},
#>   url = {https://mc-stan.org/posterior/},
#> }
#> 
#> @Article{burkner-2026-posterior,
#>   title = {posterior: Tools for Working with Posterior Distributions in R},
#>   author = {Paul-Christian B\u00fcrkner and Jonah Gabry and Matthew Kay and Aki Vehtari},
#>   journal = {Journal of Open Source Software},
#>   year = {2026},
#>   volume = {11},
#>   number = {122},
#>   pages = {10526},
#>   doi = {10.21105/joss.10526},
#>   url = {https://doi.org/10.21105/joss.10526},
#>   publisher = {The Open Journal},
#>   encoding = {UTF-8},
#> }
#> 
#> @Article{vehtari-2021-rhat,
#>   title = {Rank-normalization, folding, and localization: An improved R-hat for assessing convergence of MCMC (with discussion)},
#>   author = {Aki Vehtari and Andrew Gelman and Daniel Simpson and Bob Carpenter and Paul-Christian B\u00fcrkner},
#>   journal = {Bayesian Analysis},
#>   year = {2021},
#>   volume = {16},
#>   number = {2},
#>   pages = {667--718},
#>   doi = {10.1214/20-BA1221},
#> }
#> 
#> @Manual{projpred,
#>   title = {Projection Predictive Feature Selection},
#>   author = {Juho Piironen and Markus Paasiniemi and Alejandro Catalina and Frank Weber and Osvaldo Martin and Aki Vehtari},
#>   year = {2026},
#>   note = {R package version 3.1.0, https://discourse.mc-stan.org},
#>   url = {https://mc-stan.org/projpred/},
#> }
#> 
#> @Manual{shinystan,
#>   title = {Interactive Visual and Numerical Diagnostics and Posterior
#> Analysis for Bayesian Models},
#>   author = {Jonah Gabry and Duco Veen},
#>   year = {2025},
#>   note = {R package version 2.7.0, https://discourse.mc-stan.org},
#>   url = {https://mc-stan.org/shinystan/},
#> }
#> 
#> @Manual{stanflow,
#>   title = {A Mildly Opinionated Stan Bayesian Workflow},
#>   author = {Visruth {Srimath Kandali}},
#>   year = {2026},
#>   note = {R package version 0.2.0, https://discourse.mc-stan.org},
#>   url = {https://mc-stan.org/stanflow/},
#> }
#> 
#> @Manual{,
#>   title = {R: A Language and Environment for Statistical Computing},
#>   author = {{R Core Team}},
#>   organization = {R Foundation for Statistical Computing},
#>   address = {Vienna, Austria},
#>   year = {2026},
#>   doi = {10.32614/R.manuals},
#>   url = {https://www.R-project.org/},
#> }
#> 
#> @Article{vehtari-2017-loo,
#>   title = {Practical Bayesian model evaluation using leave-one-out cross-validation and WAIC},
#>   author = {Aki Vehtari and Andrew Gelman and Jonah Gabry},
#>   journal = {Statistics and Computing},
#>   year = {2017},
#>   volume = {27},
#>   number = {5},
#>   pages = {1413--1432},
#>   doi = {10.1007/s11222-016-9696-4},
#>   note = {arXiv preprint: https://arxiv.org/abs/1507.04544},
#> }
#> 
#> @Article{vehtari-2024-psis,
#>   title = {Pareto smoothed importance sampling},
#>   author = {Aki Vehtari and Daniel Simpson and Andrew Gelman and Yuling Yao and Jonah Gabry},
#>   journal = {Journal of Machine Learning Research},
#>   year = {2024},
#>   volume = {25},
#>   number = {72},
#>   pages = {1--58},
#>   url = {https://jmlr.org/papers/v25/19-556.html},
#> }
```
