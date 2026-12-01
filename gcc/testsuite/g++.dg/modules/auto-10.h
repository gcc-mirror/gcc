struct false_type { static constexpr bool value = false; };
template <typename...> struct trait { using type = int; };
template <typename T> struct remove_cv { using type = T; };
template <typename T> using remove_cv_t = typename remove_cv<T>::type;

template <template<typename...> class T, typename A, typename B>
constexpr auto impl_v = false_type{};

template <template<typename...> class T, typename A, typename B>
using alias_t = remove_cv_t<decltype(impl_v<T, A, B>)>;
