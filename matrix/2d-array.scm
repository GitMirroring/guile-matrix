(define-module (math matrix 2d-array)
  :export (array:2d-make array:dim1 array:dim2
	   array:inc1 array:inc2
	   array:fop1 array:fop2
	   array:2d-as-1d
	   array:for-each-index
	   array:+scalar array:-scalar array:scalar-
	   array:*scalar array:/scalar array:scalar/
	   array:max-scalar array:min-scalar
	   array:.+ array:.- array:.* array:./ array:*
	   array:add-outer-product!
	   array:min array:max
	   array:dot array:select! array:lu array:solve array:svd
	   $sign))

(load-extension "libguile-math-matrix-2d-array"
		"scm_init_math_matrix_2d_array")
