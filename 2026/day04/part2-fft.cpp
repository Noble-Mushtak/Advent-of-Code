// Read explanation on Reddit:
// https://www.reddit.com/r/adventofcode/comments/1ye2c7h/2026_day_4_c_an_interesting_efficient_solution/

//replace Ofast with O3 for floating-point accuracy
#pragma GCC optimize("O3,unroll-loops")
#pragma GCC target("avx2,popcnt,lzcnt,abm,bmi,bmi2,fma")
#include <bits/stdc++.h>

using num = int64_t;
using namespace std;
#define rep(i, a, b) for(num i = a; i < (b); ++i)
#define REPI(t, n) for (num t = 0; t < n; ++t)
#define all(x) begin(x), end(x)
#define sz(x) (int)(x).size()
using ll = long long;
using pii = pair<int, int>;
using vi = vector<int>;
#ifdef TESTING
#define DEBUG(...) __VA_ARGS__
#else
#define DEBUG(...)
#endif

// Below is from https://github.com/kth-competitive-programming/kactl/blob/main/content/numerical/FastFourierTransform.h
typedef complex<double> C;
typedef vector<double> vd;
void fft(vector<C>& a) {
	int n = sz(a), L = 31 - __builtin_clz(n);
	static vector<complex<long double>> R(2, 1);
	static vector<C> rt(2, 1);  // (^ 10% faster if double)
	for (static int k = 2; k < n; k *= 2) {
		R.resize(n); rt.resize(n);
		auto x = polar(1.0L, acos(-1.0L) / k);
		rep(i,k,2*k) rt[i] = R[i] = i&1 ? R[i/2] * x : R[i/2];
	}
	vi rev(n);
	rep(i,0,n) rev[i] = (rev[i / 2] | (i & 1) << L) / 2;
	rep(i,0,n) if (i < rev[i]) swap(a[i], a[rev[i]]);
	for (int k = 1; k < n; k *= 2)
		for (int i = 0; i < n; i += 2 * k) rep(j,0,k) {
			// C z = rt[j+k] * a[i+j+k]; // (25% faster if hand-rolled)  /// include-line
			auto x = (double *)&rt[j+k], y = (double *)&a[i+j+k];        /// exclude-line
			C z(x[0]*y[0] - x[1]*y[1], x[0]*y[1] + x[1]*y[0]);           /// exclude-line
			a[i + j + k] = a[i + j] - z;
			a[i + j] += z;
		}
}
vector<C> conv(const vector<C>& a, const vector<C>& b) {
	if (a.empty() || b.empty()) return {};
	vector<C> res(sz(a) + sz(b) - 1);
	int L = 32 - __builtin_clz(sz(res)), n = 1 << L;
	vector<C> in1(n), in2(n);
	copy(all(a), begin(in1));
	fft(in1);
    copy(all(b), begin(in2));
    fft(in2);
    rep(i,0,n) in1[i] = conj(in1[i]*in2[i]);
	fft(in1);
	rep(i,0,sz(res)) res[i] = conj(in1[i])/((double)n);
	return res;
}

int main() {
    std::mt19937 gen(1024);
    std::uniform_real_distribution<> angleDis(0.0, 2*M_PI);
    std::uniform_real_distribution<> lenDis(10000, 50000);
    map<char, double> angleMap, lenMap1, lenMap2;
    vector<C> poly1, poly2;
    
    string line;
    while (getline(cin, line) && !line.empty()) {
        for (char ch : line) {
            // Wildcards can not mismatch with any character,
            // so just make wildcards 0:
            if (ch == '?') {
                poly1.push_back(0.0);
                poly2.push_back(0.0);
                continue;
            }
            // 
            if (lenMap1[ch] == 0) {
                angleMap[ch] = angleDis(gen);
                lenMap1[ch] = lenDis(gen);
                lenMap2[ch] = lenDis(gen);
            }
            poly1.push_back(polar(lenMap1[ch], angleMap[ch]));
            poly2.push_back(polar(lenMap2[ch], angleMap[ch]));
        }
    }

    // Compute cross-correlation of poly1 and poly2:
    // First, take the conjugate of poly1, so every character in poly1 has the
    // opposite angle that it has in poly2. Then, reverse poly1, then do
    // convolution.
    num N = sz(poly1);
    for (C &x : poly1) x = conj(x);
    reverse(all(poly1));
    auto prod = conv(poly1, poly2);
    
    rep(ans, 1, N+1) {
        bool good = true;
        // prod[N-1-tst] represents the term of the cross-correlation which is
        // the inner product of poly1 by poly2 shifted by tst spaces to the
        // right. For ans to be a valid answer, we need prod[N-1-tst] to be a
        // real number for all tst which are multiples of ans.
        for (num tst = ans; tst < N; tst += ans) {
            // Since the complex numbers are >=10^4 in magnitude, it's very
            // unlikely the imaginary part will be < 1 unless the number is
            // actually real, so 1e-1 is an acceptable epsilon to check if a
            // number is real, while allowing for a good amount of
            // floating-point rounding error.
            if (abs(prod[N-1-tst].imag()) > 1e-1) {
                good = false;
                break;
            }
        }
        if (good) {
            cout << ans << "\n";
            break;
        }
    }
}
