# Engine Benchmark Report

- **commit**: f72ae24
- **warmup**: 3
- **iterations**: 20
- **benchmarks**: regexp_match,dispatch,property_access,function_call,closure_capture,array_push,class_creation
- **date**: 2026-03-27 19:07:20

## Summary

| Benchmark | Mean | Median | Stddev | CV | CI 95% | GC Minor | GC Major |
|-----------|------|--------|--------|----|--------|----------|----------|
| array_push | 7.71ms | 7.68ms | 84.36us | 1.1% | 7.67ms..7.75ms | 1.8M | 90.4K |
| class_creation | 18.38ms | 18.28ms | 336.80us | 1.8% | 18.23ms..18.54ms | 3.3M | 623.9K |
| closure_capture | 10.77ms | 10.81ms | 225.62us | 2.1% | 10.67ms..10.87ms | 2.6M | 1.3M |
| dispatch | 12.70ms | 12.80ms | 237.26us | 1.9% | 12.59ms..12.81ms | 2.4M | 26.9K |
| function_call | 27.59ms | 27.53ms | 341.99us | 1.2% | 27.44ms..27.74ms | 7.3M | 32.2K |
| property_access | 20.96ms | 20.92ms | 113.24us | 0.5% | 20.91ms..21.02ms | 5.0M | 62.3K |
| regexp_match | 12.32ms | 12.34ms | 83.12us | 0.7% | 12.28ms..12.35ms | 3.4M | 30.7K |

## Phase Breakdown

| Benchmark | Parse | Analyze | Compile | Execute | Execute % |
|-----------|-------|---------|---------|---------|----------|
| array_push | 308.04us | 18.84us | 35.05us | 8.00ms | 95.7% |
| class_creation | 223.16us | 22.89us | 42.92us | 20.12ms | 98.6% |
| closure_capture | 122.07us | 12.87us | 25.03us | 13.24ms | 98.8% |
| dispatch | 88.93us | 12.16us | 16.93us | 12.77ms | 99.1% |
| function_call | 234.13us | 25.03us | 52.93us | 28.39ms | 98.9% |
| property_access | 161.89us | 10.97us | 26.94us | 21.90ms | 99.1% |
| regexp_match | 170.95us | 15.97us | 26.94us | 12.45ms | 98.3% |

## Optimization Opportunities

Benchmarks sorted by execution time (slowest first):

1. **function_call**: 27.59ms mean (27.53ms median)
   - High minor GC allocation: 7.3M words/run
   - Major GC triggered: 3.0 collections/run
2. **property_access**: 20.96ms mean (20.92ms median)
   - High minor GC allocation: 5.0M words/run
   - Major GC triggered: 3.0 collections/run
3. **class_creation**: 18.38ms mean (18.28ms median)
   - High minor GC allocation: 3.3M words/run
   - Major GC triggered: 4.0 collections/run
4. **dispatch**: 12.70ms mean (12.80ms median)
   - High minor GC allocation: 2.4M words/run
   - Major GC triggered: 3.0 collections/run
5. **regexp_match**: 12.32ms mean (12.34ms median)
   - High minor GC allocation: 3.4M words/run
   - Major GC triggered: 3.0 collections/run
6. **closure_capture**: 10.77ms mean (10.81ms median)
   - High minor GC allocation: 2.6M words/run
   - Major GC triggered: 3.0 collections/run
7. **array_push**: 7.71ms mean (7.68ms median)
   - High minor GC allocation: 1.8M words/run
   - Major GC triggered: 4.0 collections/run
