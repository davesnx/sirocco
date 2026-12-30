# Engine Benchmark Report

- **commit**: f72ae24
- **warmup**: 3
- **iterations**: 20
- **benchmarks**: all
- **date**: 2026-03-27 18:04:13

## Summary

| Benchmark | Mean | Median | Stddev | CV | CI 95% | GC Minor | GC Major |
|-----------|------|--------|--------|----|--------|----------|----------|
| array_push | 7.15ms | 7.14ms | 31.91us | 0.4% | 7.13ms..7.16ms | 1.6M | 90.3K |
| class_creation | 17.90ms | 17.86ms | 223.93us | 1.3% | 17.80ms..18.00ms | 3.0M | 623.8K |
| closure_capture | 10.34ms | 10.30ms | 205.33us | 2.0% | 10.24ms..10.44ms | 2.5M | 1.3M |
| dispatch | 12.69ms | 12.68ms | 147.76us | 1.2% | 12.63ms..12.76ms | 2.4M | 26.9K |
| function_call | 28.34ms | 27.65ms | 1.56ms | 5.5% | 27.62ms..29.06ms | 7.0M | 32.3K |
| gc_pressure | 23.17ms | 22.55ms | 1.30ms | 5.6% | 22.58ms..23.75ms | 6.6M | 190.8K |
| json_parse | 118.09ms | 117.12ms | 2.16ms | 1.8% | 117.09ms..119.09ms | 39.9M | 2.0M |
| property_access | 21.63ms | 21.54ms | 293.13us | 1.4% | 21.49ms..21.78ms | 3.8M | 62.3K |
| regexp_match | 12.41ms | 12.38ms | 103.50us | 0.8% | 12.37ms..12.46ms | 2.7M | 30.7K |
| startup | 66.03us | 65.28us | 1.89us | 2.9% | 65.16us..66.91us | 30.9K | 148 |
| string_concat | 14.11ms | 14.03ms | 199.56us | 1.4% | 14.02ms..14.20ms | 3.7M | 633.6K |

## Phase Breakdown

| Benchmark | Parse | Analyze | Compile | Execute | Execute % |
|-----------|-------|---------|---------|---------|----------|
| array_push | 198.13us | 16.93us | 35.05us | 7.99ms | 97.0% |
| class_creation | 204.09us | 17.88us | 41.01us | 20.45ms | 98.7% |
| closure_capture | 106.10us | 8.82us | 23.13us | 15.99ms | 99.1% |
| dispatch | 51.02us | 5.96us | 11.92us | 12.87ms | 99.5% |
| function_call | 188.11us | 16.93us | 43.15us | 28.52ms | 99.1% |
| gc_pressure | 165.94us | 13.11us | 36.95us | 24.31ms | 99.1% |
| json_parse | 205.04us | 20.98us | 36.00us | 121.63ms | 99.8% |
| property_access | 200.03us | 15.02us | 45.06us | 22.12ms | 98.8% |
| regexp_match | 125.89us | 10.01us | 21.93us | 12.63ms | 98.8% |
| startup | 4.77us | 1.19us | 0ns | 954ns | 13.8% |
| string_concat | 135.90us | 10.01us | 30.04us | 13.86ms | 98.7% |

## Optimization Opportunities

Benchmarks sorted by execution time (slowest first):

1. **json_parse**: 118.09ms mean (117.12ms median)
   - High minor GC allocation: 39.9M words/run
   - Major GC triggered: 13.0 collections/run
2. **function_call**: 28.34ms mean (27.65ms median)
   - High minor GC allocation: 7.0M words/run
   - Major GC triggered: 3.0 collections/run
   - High variance (CV=5.5%) — results may be noisy
3. **gc_pressure**: 23.17ms mean (22.55ms median)
   - High minor GC allocation: 6.6M words/run
   - Major GC triggered: 3.0 collections/run
   - High variance (CV=5.6%) — results may be noisy
4. **property_access**: 21.63ms mean (21.54ms median)
   - High minor GC allocation: 3.8M words/run
   - Major GC triggered: 3.0 collections/run
5. **class_creation**: 17.90ms mean (17.86ms median)
   - High minor GC allocation: 3.0M words/run
   - Major GC triggered: 4.0 collections/run
6. **string_concat**: 14.11ms mean (14.03ms median)
   - High minor GC allocation: 3.7M words/run
   - Major GC triggered: 6.0 collections/run
7. **dispatch**: 12.69ms mean (12.68ms median)
   - High minor GC allocation: 2.4M words/run
   - Major GC triggered: 3.0 collections/run
8. **regexp_match**: 12.41ms mean (12.38ms median)
   - High minor GC allocation: 2.7M words/run
   - Major GC triggered: 3.0 collections/run
9. **closure_capture**: 10.34ms mean (10.30ms median)
   - High minor GC allocation: 2.5M words/run
   - Major GC triggered: 3.0 collections/run
10. **array_push**: 7.15ms mean (7.14ms median)
   - High minor GC allocation: 1.6M words/run
   - Major GC triggered: 3.0 collections/run
11. **startup**: 66.03us mean (65.28us median)
   - Major GC triggered: 3.0 collections/run
