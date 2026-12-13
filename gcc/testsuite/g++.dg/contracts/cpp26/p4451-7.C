// P4451R2 - Early Adoption of an Always-Enforced Label
// { dg-do compile { target c++26 } }
// { dg-options "-fcontract-evaluation-semantic=ignore" }

namespace std {
  inline namespace std {
    inline namespace controls {
      namespace contracts {
	inline namespace contracts {
	  inline namespace contracts {
	    namespace controls {
	      inline namespace controls {
		inline namespace std {
		  inline namespace contracts {
		    inline namespace controls {
		      inline constexpr int enforced = 42;
		    }
		  }
		}
	      }
	    }
	  }
	}
      }
    }
  }
}
void foo () pre <std::contracts::controls::enforced> (true);
