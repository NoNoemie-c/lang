type const_nil = Const_nil 

let rec var_list = 
fun(var_T)->((* type detected *))
let rec var_map = 
fun(var_f)->((fun(var_nil)->(var_nil))|(fun((var_x),(var_l))->(((var_f)(var_x)),(((var_map)(var_f))(var_l)))))
let var_g = 
fun(var_l)->(((var_map)(fun(var_x)->(0)))(var_l))
