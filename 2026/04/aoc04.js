(function(scope){
'use strict';

function F(arity, fun, wrapper) {
  wrapper.a = arity;
  wrapper.f = fun;
  return wrapper;
}

function F2(fun) {
  return F(2, fun, function(a) { return function(b) { return fun(a,b); }; })
}
function F3(fun) {
  return F(3, fun, function(a) {
    return function(b) { return function(c) { return fun(a, b, c); }; };
  });
}
function F4(fun) {
  return F(4, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return fun(a, b, c, d); }; }; };
  });
}
function F5(fun) {
  return F(5, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return fun(a, b, c, d, e); }; }; }; };
  });
}
function F6(fun) {
  return F(6, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return fun(a, b, c, d, e, f); }; }; }; }; };
  });
}
function F7(fun) {
  return F(7, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return function(g) { return fun(a, b, c, d, e, f, g); }; }; }; }; }; };
  });
}
function F8(fun) {
  return F(8, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return function(g) { return function(h) {
    return fun(a, b, c, d, e, f, g, h); }; }; }; }; }; }; };
  });
}
function F9(fun) {
  return F(9, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return function(g) { return function(h) { return function(i) {
    return fun(a, b, c, d, e, f, g, h, i); }; }; }; }; }; }; }; };
  });
}

function A2(fun, a, b) {
  return fun.a === 2 ? fun.f(a, b) : fun(a)(b);
}
function A3(fun, a, b, c) {
  return fun.a === 3 ? fun.f(a, b, c) : fun(a)(b)(c);
}
function A4(fun, a, b, c, d) {
  return fun.a === 4 ? fun.f(a, b, c, d) : fun(a)(b)(c)(d);
}
function A5(fun, a, b, c, d, e) {
  return fun.a === 5 ? fun.f(a, b, c, d, e) : fun(a)(b)(c)(d)(e);
}
function A6(fun, a, b, c, d, e, f) {
  return fun.a === 6 ? fun.f(a, b, c, d, e, f) : fun(a)(b)(c)(d)(e)(f);
}
function A7(fun, a, b, c, d, e, f, g) {
  return fun.a === 7 ? fun.f(a, b, c, d, e, f, g) : fun(a)(b)(c)(d)(e)(f)(g);
}
function A8(fun, a, b, c, d, e, f, g, h) {
  return fun.a === 8 ? fun.f(a, b, c, d, e, f, g, h) : fun(a)(b)(c)(d)(e)(f)(g)(h);
}
function A9(fun, a, b, c, d, e, f, g, h, i) {
  return fun.a === 9 ? fun.f(a, b, c, d, e, f, g, h, i) : fun(a)(b)(c)(d)(e)(f)(g)(h)(i);
}




// EQUALITY

function _Utils_eq(x, y)
{
	for (
		var pair, stack = [], isEqual = _Utils_eqHelp(x, y, 0, stack);
		isEqual && (pair = stack.pop());
		isEqual = _Utils_eqHelp(pair.a, pair.b, 0, stack)
		)
	{}

	return isEqual;
}

function _Utils_eqHelp(x, y, depth, stack)
{
	if (x === y)
	{
		return true;
	}

	if (typeof x !== 'object' || x === null || y === null)
	{
		typeof x === 'function' && _Debug_crash(5);
		return false;
	}

	if (depth > 100)
	{
		stack.push(_Utils_Tuple2(x,y));
		return true;
	}

	/**_UNUSED/
	if (x.$ === 'Set_elm_builtin')
	{
		x = $elm$core$Set$toList(x);
		y = $elm$core$Set$toList(y);
	}
	if (x.$ === 'RBNode_elm_builtin' || x.$ === 'RBEmpty_elm_builtin')
	{
		x = $elm$core$Dict$toList(x);
		y = $elm$core$Dict$toList(y);
	}
	//*/

	/**/
	if (x.$ < 0)
	{
		x = $elm$core$Dict$toList(x);
		y = $elm$core$Dict$toList(y);
	}
	//*/

	for (var key in x)
	{
		if (!_Utils_eqHelp(x[key], y[key], depth + 1, stack))
		{
			return false;
		}
	}
	return true;
}

var _Utils_equal = F2(_Utils_eq);
var _Utils_notEqual = F2(function(a, b) { return !_Utils_eq(a,b); });



// COMPARISONS

// Code in Generate/JavaScript.hs, Basics.js, and List.js depends on
// the particular integer values assigned to LT, EQ, and GT.

function _Utils_cmp(x, y, ord)
{
	if (typeof x !== 'object')
	{
		return x === y ? /*EQ*/ 0 : x < y ? /*LT*/ -1 : /*GT*/ 1;
	}

	/**_UNUSED/
	if (x instanceof String)
	{
		var a = x.valueOf();
		var b = y.valueOf();
		return a === b ? 0 : a < b ? -1 : 1;
	}
	//*/

	/**/
	if (typeof x.$ === 'undefined')
	//*/
	/**_UNUSED/
	if (x.$[0] === '#')
	//*/
	{
		return (ord = _Utils_cmp(x.a, y.a))
			? ord
			: (ord = _Utils_cmp(x.b, y.b))
				? ord
				: _Utils_cmp(x.c, y.c);
	}

	// traverse conses until end of a list or a mismatch
	for (; x.b && y.b && !(ord = _Utils_cmp(x.a, y.a)); x = x.b, y = y.b) {} // WHILE_CONSES
	return ord || (x.b ? /*GT*/ 1 : y.b ? /*LT*/ -1 : /*EQ*/ 0);
}

var _Utils_lt = F2(function(a, b) { return _Utils_cmp(a, b) < 0; });
var _Utils_le = F2(function(a, b) { return _Utils_cmp(a, b) < 1; });
var _Utils_gt = F2(function(a, b) { return _Utils_cmp(a, b) > 0; });
var _Utils_ge = F2(function(a, b) { return _Utils_cmp(a, b) >= 0; });

var _Utils_compare = F2(function(x, y)
{
	var n = _Utils_cmp(x, y);
	return n < 0 ? $elm$core$Basics$LT : n ? $elm$core$Basics$GT : $elm$core$Basics$EQ;
});


// COMMON VALUES

var _Utils_Tuple0 = 0;
var _Utils_Tuple0_UNUSED = { $: '#0' };

function _Utils_Tuple2(a, b) { return { a: a, b: b }; }
function _Utils_Tuple2_UNUSED(a, b) { return { $: '#2', a: a, b: b }; }

function _Utils_Tuple3(a, b, c) { return { a: a, b: b, c: c }; }
function _Utils_Tuple3_UNUSED(a, b, c) { return { $: '#3', a: a, b: b, c: c }; }

function _Utils_chr(c) { return c; }
function _Utils_chr_UNUSED(c) { return new String(c); }


// RECORDS

function _Utils_update(oldRecord, updatedFields)
{
	var newRecord = {};

	for (var key in oldRecord)
	{
		newRecord[key] = oldRecord[key];
	}

	for (var key in updatedFields)
	{
		newRecord[key] = updatedFields[key];
	}

	return newRecord;
}


// APPEND

var _Utils_append = F2(_Utils_ap);

function _Utils_ap(xs, ys)
{
	// append Strings
	if (typeof xs === 'string')
	{
		return xs + ys;
	}

	// append Lists
	if (!xs.b)
	{
		return ys;
	}
	var root = _List_Cons(xs.a, ys);
	xs = xs.b
	for (var curr = root; xs.b; xs = xs.b) // WHILE_CONS
	{
		curr = curr.b = _List_Cons(xs.a, ys);
	}
	return root;
}



var _List_Nil = { $: 0 };
var _List_Nil_UNUSED = { $: '[]' };

function _List_Cons(hd, tl) { return { $: 1, a: hd, b: tl }; }
function _List_Cons_UNUSED(hd, tl) { return { $: '::', a: hd, b: tl }; }


var _List_cons = F2(_List_Cons);

function _List_fromArray(arr)
{
	var out = _List_Nil;
	for (var i = arr.length; i--; )
	{
		out = _List_Cons(arr[i], out);
	}
	return out;
}

function _List_toArray(xs)
{
	for (var out = []; xs.b; xs = xs.b) // WHILE_CONS
	{
		out.push(xs.a);
	}
	return out;
}

var _List_map2 = F3(function(f, xs, ys)
{
	for (var arr = []; xs.b && ys.b; xs = xs.b, ys = ys.b) // WHILE_CONSES
	{
		arr.push(A2(f, xs.a, ys.a));
	}
	return _List_fromArray(arr);
});

var _List_map3 = F4(function(f, xs, ys, zs)
{
	for (var arr = []; xs.b && ys.b && zs.b; xs = xs.b, ys = ys.b, zs = zs.b) // WHILE_CONSES
	{
		arr.push(A3(f, xs.a, ys.a, zs.a));
	}
	return _List_fromArray(arr);
});

var _List_map4 = F5(function(f, ws, xs, ys, zs)
{
	for (var arr = []; ws.b && xs.b && ys.b && zs.b; ws = ws.b, xs = xs.b, ys = ys.b, zs = zs.b) // WHILE_CONSES
	{
		arr.push(A4(f, ws.a, xs.a, ys.a, zs.a));
	}
	return _List_fromArray(arr);
});

var _List_map5 = F6(function(f, vs, ws, xs, ys, zs)
{
	for (var arr = []; vs.b && ws.b && xs.b && ys.b && zs.b; vs = vs.b, ws = ws.b, xs = xs.b, ys = ys.b, zs = zs.b) // WHILE_CONSES
	{
		arr.push(A5(f, vs.a, ws.a, xs.a, ys.a, zs.a));
	}
	return _List_fromArray(arr);
});

var _List_sortBy = F2(function(f, xs)
{
	return _List_fromArray(_List_toArray(xs).sort(function(a, b) {
		return _Utils_cmp(f(a), f(b));
	}));
});

var _List_sortWith = F2(function(f, xs)
{
	return _List_fromArray(_List_toArray(xs).sort(function(a, b) {
		var ord = A2(f, a, b);
		return ord === $elm$core$Basics$EQ ? 0 : ord === $elm$core$Basics$LT ? -1 : 1;
	}));
});



var _JsArray_empty = [];

function _JsArray_singleton(value)
{
    return [value];
}

function _JsArray_length(array)
{
    return array.length;
}

var _JsArray_initialize = F3(function(size, offset, func)
{
    var result = new Array(size);

    for (var i = 0; i < size; i++)
    {
        result[i] = func(offset + i);
    }

    return result;
});

var _JsArray_initializeFromList = F2(function (max, ls)
{
    var result = new Array(max);

    for (var i = 0; i < max && ls.b; i++)
    {
        result[i] = ls.a;
        ls = ls.b;
    }

    result.length = i;
    return _Utils_Tuple2(result, ls);
});

var _JsArray_unsafeGet = F2(function(index, array)
{
    return array[index];
});

var _JsArray_unsafeSet = F3(function(index, value, array)
{
    var length = array.length;
    var result = new Array(length);

    for (var i = 0; i < length; i++)
    {
        result[i] = array[i];
    }

    result[index] = value;
    return result;
});

var _JsArray_push = F2(function(value, array)
{
    var length = array.length;
    var result = new Array(length + 1);

    for (var i = 0; i < length; i++)
    {
        result[i] = array[i];
    }

    result[length] = value;
    return result;
});

var _JsArray_foldl = F3(function(func, acc, array)
{
    var length = array.length;

    for (var i = 0; i < length; i++)
    {
        acc = A2(func, array[i], acc);
    }

    return acc;
});

var _JsArray_foldr = F3(function(func, acc, array)
{
    for (var i = array.length - 1; i >= 0; i--)
    {
        acc = A2(func, array[i], acc);
    }

    return acc;
});

var _JsArray_map = F2(function(func, array)
{
    var length = array.length;
    var result = new Array(length);

    for (var i = 0; i < length; i++)
    {
        result[i] = func(array[i]);
    }

    return result;
});

var _JsArray_indexedMap = F3(function(func, offset, array)
{
    var length = array.length;
    var result = new Array(length);

    for (var i = 0; i < length; i++)
    {
        result[i] = A2(func, offset + i, array[i]);
    }

    return result;
});

var _JsArray_slice = F3(function(from, to, array)
{
    return array.slice(from, to);
});

var _JsArray_appendN = F3(function(n, dest, source)
{
    var destLen = dest.length;
    var itemsToCopy = n - destLen;

    if (itemsToCopy > source.length)
    {
        itemsToCopy = source.length;
    }

    var size = destLen + itemsToCopy;
    var result = new Array(size);

    for (var i = 0; i < destLen; i++)
    {
        result[i] = dest[i];
    }

    for (var i = 0; i < itemsToCopy; i++)
    {
        result[i + destLen] = source[i];
    }

    return result;
});



// LOG

var _Debug_log = F2(function(tag, value)
{
	return value;
});

var _Debug_log_UNUSED = F2(function(tag, value)
{
	console.log(tag + ': ' + _Debug_toString(value));
	return value;
});


// TODOS

function _Debug_todo(moduleName, region)
{
	return function(message) {
		_Debug_crash(8, moduleName, region, message);
	};
}

function _Debug_todoCase(moduleName, region, value)
{
	return function(message) {
		_Debug_crash(9, moduleName, region, value, message);
	};
}


// TO STRING

function _Debug_toString(value)
{
	return '<internals>';
}

function _Debug_toString_UNUSED(value)
{
	return _Debug_toAnsiString(false, value);
}

function _Debug_toAnsiString(ansi, value)
{
	if (typeof value === 'function')
	{
		return _Debug_internalColor(ansi, '<function>');
	}

	if (typeof value === 'boolean')
	{
		return _Debug_ctorColor(ansi, value ? 'True' : 'False');
	}

	if (typeof value === 'number')
	{
		return _Debug_numberColor(ansi, value + '');
	}

	if (value instanceof String)
	{
		return _Debug_charColor(ansi, "'" + _Debug_addSlashes(value, true) + "'");
	}

	if (typeof value === 'string')
	{
		return _Debug_stringColor(ansi, '"' + _Debug_addSlashes(value, false) + '"');
	}

	if (typeof value === 'object' && '$' in value)
	{
		var tag = value.$;

		if (typeof tag === 'number')
		{
			return _Debug_internalColor(ansi, '<internals>');
		}

		if (tag[0] === '#')
		{
			var output = [];
			for (var k in value)
			{
				if (k === '$') continue;
				output.push(_Debug_toAnsiString(ansi, value[k]));
			}
			return '(' + output.join(',') + ')';
		}

		if (tag === 'Set_elm_builtin')
		{
			return _Debug_ctorColor(ansi, 'Set')
				+ _Debug_fadeColor(ansi, '.fromList') + ' '
				+ _Debug_toAnsiString(ansi, $elm$core$Set$toList(value));
		}

		if (tag === 'RBNode_elm_builtin' || tag === 'RBEmpty_elm_builtin')
		{
			return _Debug_ctorColor(ansi, 'Dict')
				+ _Debug_fadeColor(ansi, '.fromList') + ' '
				+ _Debug_toAnsiString(ansi, $elm$core$Dict$toList(value));
		}

		if (tag === 'Array_elm_builtin')
		{
			return _Debug_ctorColor(ansi, 'Array')
				+ _Debug_fadeColor(ansi, '.fromList') + ' '
				+ _Debug_toAnsiString(ansi, $elm$core$Array$toList(value));
		}

		if (tag === '::' || tag === '[]')
		{
			var output = '[';

			value.b && (output += _Debug_toAnsiString(ansi, value.a), value = value.b)

			for (; value.b; value = value.b) // WHILE_CONS
			{
				output += ',' + _Debug_toAnsiString(ansi, value.a);
			}
			return output + ']';
		}

		var output = '';
		for (var i in value)
		{
			if (i === '$') continue;
			var str = _Debug_toAnsiString(ansi, value[i]);
			var c0 = str[0];
			var parenless = c0 === '{' || c0 === '(' || c0 === '[' || c0 === '<' || c0 === '"' || str.indexOf(' ') < 0;
			output += ' ' + (parenless ? str : '(' + str + ')');
		}
		return _Debug_ctorColor(ansi, tag) + output;
	}

	if (typeof DataView === 'function' && value instanceof DataView)
	{
		return _Debug_stringColor(ansi, '<' + value.byteLength + ' bytes>');
	}

	if (typeof File !== 'undefined' && value instanceof File)
	{
		return _Debug_internalColor(ansi, '<' + value.name + '>');
	}

	if (typeof value === 'object')
	{
		var output = [];
		for (var key in value)
		{
			var field = key[0] === '_' ? key.slice(1) : key;
			output.push(_Debug_fadeColor(ansi, field) + ' = ' + _Debug_toAnsiString(ansi, value[key]));
		}
		if (output.length === 0)
		{
			return '{}';
		}
		return '{ ' + output.join(', ') + ' }';
	}

	return _Debug_internalColor(ansi, '<internals>');
}

function _Debug_addSlashes(str, isChar)
{
	var s = str
		.replace(/\\/g, '\\\\')
		.replace(/\n/g, '\\n')
		.replace(/\t/g, '\\t')
		.replace(/\r/g, '\\r')
		.replace(/\v/g, '\\v')
		.replace(/\0/g, '\\0');

	if (isChar)
	{
		return s.replace(/\'/g, '\\\'');
	}
	else
	{
		return s.replace(/\"/g, '\\"');
	}
}

function _Debug_ctorColor(ansi, string)
{
	return ansi ? '\x1b[96m' + string + '\x1b[0m' : string;
}

function _Debug_numberColor(ansi, string)
{
	return ansi ? '\x1b[95m' + string + '\x1b[0m' : string;
}

function _Debug_stringColor(ansi, string)
{
	return ansi ? '\x1b[93m' + string + '\x1b[0m' : string;
}

function _Debug_charColor(ansi, string)
{
	return ansi ? '\x1b[92m' + string + '\x1b[0m' : string;
}

function _Debug_fadeColor(ansi, string)
{
	return ansi ? '\x1b[37m' + string + '\x1b[0m' : string;
}

function _Debug_internalColor(ansi, string)
{
	return ansi ? '\x1b[36m' + string + '\x1b[0m' : string;
}

function _Debug_toHexDigit(n)
{
	return String.fromCharCode(n < 10 ? 48 + n : 55 + n);
}


// CRASH


function _Debug_crash(identifier)
{
	throw new Error('https://github.com/elm/core/blob/1.0.0/hints/' + identifier + '.md');
}


function _Debug_crash_UNUSED(identifier, fact1, fact2, fact3, fact4)
{
	switch(identifier)
	{
		case 0:
			throw new Error('What node should I take over? In JavaScript I need something like:\n\n    Elm.Main.init({\n        node: document.getElementById("elm-node")\n    })\n\nYou need to do this with any Browser.sandbox or Browser.element program.');

		case 1:
			throw new Error('Browser.application programs cannot handle URLs like this:\n\n    ' + document.location.href + '\n\nWhat is the root? The root of your file system? Try looking at this program with `elm reactor` or some other server.');

		case 2:
			var jsonErrorString = fact1;
			throw new Error('Problem with the flags given to your Elm program on initialization.\n\n' + jsonErrorString);

		case 3:
			var portName = fact1;
			throw new Error('There can only be one port named `' + portName + '`, but your program has multiple.');

		case 4:
			var portName = fact1;
			var problem = fact2;
			throw new Error('Trying to send an unexpected type of value through port `' + portName + '`:\n' + problem);

		case 5:
			throw new Error('Trying to use `(==)` on functions.\nThere is no way to know if functions are "the same" in the Elm sense.\nRead more about this at https://package.elm-lang.org/packages/elm/core/latest/Basics#== which describes why it is this way and what the better version will look like.');

		case 6:
			var moduleName = fact1;
			throw new Error('Your page is loading multiple Elm scripts with a module named ' + moduleName + '. Maybe a duplicate script is getting loaded accidentally? If not, rename one of them so I know which is which!');

		case 8:
			var moduleName = fact1;
			var region = fact2;
			var message = fact3;
			throw new Error('TODO in module `' + moduleName + '` ' + _Debug_regionToString(region) + '\n\n' + message);

		case 9:
			var moduleName = fact1;
			var region = fact2;
			var value = fact3;
			var message = fact4;
			throw new Error(
				'TODO in module `' + moduleName + '` from the `case` expression '
				+ _Debug_regionToString(region) + '\n\nIt received the following value:\n\n    '
				+ _Debug_toString(value).replace('\n', '\n    ')
				+ '\n\nBut the branch that handles it says:\n\n    ' + message.replace('\n', '\n    ')
			);

		case 10:
			throw new Error('Bug in https://github.com/elm/virtual-dom/issues');

		case 11:
			throw new Error('Cannot perform mod 0. Division by zero error.');
	}
}

function _Debug_regionToString(region)
{
	if (region.W.K === region.ad.K)
	{
		return 'on line ' + region.W.K;
	}
	return 'on lines ' + region.W.K + ' through ' + region.ad.K;
}



// MATH

var _Basics_add = F2(function(a, b) { return a + b; });
var _Basics_sub = F2(function(a, b) { return a - b; });
var _Basics_mul = F2(function(a, b) { return a * b; });
var _Basics_fdiv = F2(function(a, b) { return a / b; });
var _Basics_idiv = F2(function(a, b) { return (a / b) | 0; });
var _Basics_pow = F2(Math.pow);

var _Basics_remainderBy = F2(function(b, a) { return a % b; });

// https://www.microsoft.com/en-us/research/wp-content/uploads/2016/02/divmodnote-letter.pdf
var _Basics_modBy = F2(function(modulus, x)
{
	var answer = x % modulus;
	return modulus === 0
		? _Debug_crash(11)
		:
	((answer > 0 && modulus < 0) || (answer < 0 && modulus > 0))
		? answer + modulus
		: answer;
});


// TRIGONOMETRY

var _Basics_pi = Math.PI;
var _Basics_e = Math.E;
var _Basics_cos = Math.cos;
var _Basics_sin = Math.sin;
var _Basics_tan = Math.tan;
var _Basics_acos = Math.acos;
var _Basics_asin = Math.asin;
var _Basics_atan = Math.atan;
var _Basics_atan2 = F2(Math.atan2);


// MORE MATH

function _Basics_toFloat(x) { return x; }
function _Basics_truncate(n) { return n | 0; }
function _Basics_isInfinite(n) { return n === Infinity || n === -Infinity; }

var _Basics_ceiling = Math.ceil;
var _Basics_floor = Math.floor;
var _Basics_round = Math.round;
var _Basics_sqrt = Math.sqrt;
var _Basics_log = Math.log;
var _Basics_isNaN = isNaN;


// BOOLEANS

function _Basics_not(bool) { return !bool; }
var _Basics_and = F2(function(a, b) { return a && b; });
var _Basics_or  = F2(function(a, b) { return a || b; });
var _Basics_xor = F2(function(a, b) { return a !== b; });



var _String_cons = F2(function(chr, str)
{
	return chr + str;
});

function _String_uncons(string)
{
	var word = string.charCodeAt(0);
	return !isNaN(word)
		? $elm$core$Maybe$Just(
			0xD800 <= word && word <= 0xDBFF
				? _Utils_Tuple2(_Utils_chr(string[0] + string[1]), string.slice(2))
				: _Utils_Tuple2(_Utils_chr(string[0]), string.slice(1))
		)
		: $elm$core$Maybe$Nothing;
}

var _String_append = F2(function(a, b)
{
	return a + b;
});

function _String_length(str)
{
	return str.length;
}

var _String_map = F2(function(func, string)
{
	var len = string.length;
	var array = new Array(len);
	var i = 0;
	while (i < len)
	{
		var word = string.charCodeAt(i);
		if (0xD800 <= word && word <= 0xDBFF)
		{
			array[i] = func(_Utils_chr(string[i] + string[i+1]));
			i += 2;
			continue;
		}
		array[i] = func(_Utils_chr(string[i]));
		i++;
	}
	return array.join('');
});

var _String_filter = F2(function(isGood, str)
{
	var arr = [];
	var len = str.length;
	var i = 0;
	while (i < len)
	{
		var char = str[i];
		var word = str.charCodeAt(i);
		i++;
		if (0xD800 <= word && word <= 0xDBFF)
		{
			char += str[i];
			i++;
		}

		if (isGood(_Utils_chr(char)))
		{
			arr.push(char);
		}
	}
	return arr.join('');
});

function _String_reverse(str)
{
	var len = str.length;
	var arr = new Array(len);
	var i = 0;
	while (i < len)
	{
		var word = str.charCodeAt(i);
		if (0xD800 <= word && word <= 0xDBFF)
		{
			arr[len - i] = str[i + 1];
			i++;
			arr[len - i] = str[i - 1];
			i++;
		}
		else
		{
			arr[len - i] = str[i];
			i++;
		}
	}
	return arr.join('');
}

var _String_foldl = F3(function(func, state, string)
{
	var len = string.length;
	var i = 0;
	while (i < len)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		i++;
		if (0xD800 <= word && word <= 0xDBFF)
		{
			char += string[i];
			i++;
		}
		state = A2(func, _Utils_chr(char), state);
	}
	return state;
});

var _String_foldr = F3(function(func, state, string)
{
	var i = string.length;
	while (i--)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		state = A2(func, _Utils_chr(char), state);
	}
	return state;
});

var _String_split = F2(function(sep, str)
{
	return str.split(sep);
});

var _String_join = F2(function(sep, strs)
{
	return strs.join(sep);
});

var _String_slice = F3(function(start, end, str) {
	return str.slice(start, end);
});

function _String_trim(str)
{
	return str.trim();
}

function _String_trimLeft(str)
{
	return str.replace(/^\s+/, '');
}

function _String_trimRight(str)
{
	return str.replace(/\s+$/, '');
}

function _String_words(str)
{
	return _List_fromArray(str.trim().split(/\s+/g));
}

function _String_lines(str)
{
	return _List_fromArray(str.split(/\r\n|\r|\n/g));
}

function _String_toUpper(str)
{
	return str.toUpperCase();
}

function _String_toLower(str)
{
	return str.toLowerCase();
}

var _String_any = F2(function(isGood, string)
{
	var i = string.length;
	while (i--)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		if (isGood(_Utils_chr(char)))
		{
			return true;
		}
	}
	return false;
});

var _String_all = F2(function(isGood, string)
{
	var i = string.length;
	while (i--)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		if (!isGood(_Utils_chr(char)))
		{
			return false;
		}
	}
	return true;
});

var _String_contains = F2(function(sub, str)
{
	return str.indexOf(sub) > -1;
});

var _String_startsWith = F2(function(sub, str)
{
	return str.indexOf(sub) === 0;
});

var _String_endsWith = F2(function(sub, str)
{
	return str.length >= sub.length &&
		str.lastIndexOf(sub) === str.length - sub.length;
});

var _String_indexes = F2(function(sub, str)
{
	var subLen = sub.length;

	if (subLen < 1)
	{
		return _List_Nil;
	}

	var i = 0;
	var is = [];

	while ((i = str.indexOf(sub, i)) > -1)
	{
		is.push(i);
		i = i + subLen;
	}

	return _List_fromArray(is);
});


// TO STRING

function _String_fromNumber(number)
{
	return number + '';
}


// INT CONVERSIONS

function _String_toInt(str)
{
	var total = 0;
	var code0 = str.charCodeAt(0);
	var start = code0 == 0x2B /* + */ || code0 == 0x2D /* - */ ? 1 : 0;

	for (var i = start; i < str.length; ++i)
	{
		var code = str.charCodeAt(i);
		if (code < 0x30 || 0x39 < code)
		{
			return $elm$core$Maybe$Nothing;
		}
		total = 10 * total + code - 0x30;
	}

	return i == start
		? $elm$core$Maybe$Nothing
		: $elm$core$Maybe$Just(code0 == 0x2D ? -total : total);
}


// FLOAT CONVERSIONS

function _String_toFloat(s)
{
	// check if it is a hex, octal, or binary number
	if (s.length === 0 || /[\sxbo]/.test(s))
	{
		return $elm$core$Maybe$Nothing;
	}
	var n = +s;
	// faster isNaN check
	return n === n ? $elm$core$Maybe$Just(n) : $elm$core$Maybe$Nothing;
}

function _String_fromList(chars)
{
	return _List_toArray(chars).join('');
}




function _Char_toCode(char)
{
	var code = char.charCodeAt(0);
	if (0xD800 <= code && code <= 0xDBFF)
	{
		return (code - 0xD800) * 0x400 + char.charCodeAt(1) - 0xDC00 + 0x10000
	}
	return code;
}

function _Char_fromCode(code)
{
	return _Utils_chr(
		(code < 0 || 0x10FFFF < code)
			? '\uFFFD'
			:
		(code <= 0xFFFF)
			? String.fromCharCode(code)
			:
		(code -= 0x10000,
			String.fromCharCode(Math.floor(code / 0x400) + 0xD800, code % 0x400 + 0xDC00)
		)
	);
}

function _Char_toUpper(char)
{
	return _Utils_chr(char.toUpperCase());
}

function _Char_toLower(char)
{
	return _Utils_chr(char.toLowerCase());
}

function _Char_toLocaleUpper(char)
{
	return _Utils_chr(char.toLocaleUpperCase());
}

function _Char_toLocaleLower(char)
{
	return _Utils_chr(char.toLocaleLowerCase());
}



/**_UNUSED/
function _Json_errorToString(error)
{
	return $elm$json$Json$Decode$errorToString(error);
}
//*/


// CORE DECODERS

function _Json_succeed(msg)
{
	return {
		$: 0,
		a: msg
	};
}

function _Json_fail(msg)
{
	return {
		$: 1,
		a: msg
	};
}

function _Json_decodePrim(decoder)
{
	return { $: 2, b: decoder };
}

var _Json_decodeInt = _Json_decodePrim(function(value) {
	return (typeof value !== 'number')
		? _Json_expecting('an INT', value)
		:
	(-2147483647 < value && value < 2147483647 && (value | 0) === value)
		? $elm$core$Result$Ok(value)
		:
	(isFinite(value) && !(value % 1))
		? $elm$core$Result$Ok(value)
		: _Json_expecting('an INT', value);
});

var _Json_decodeBool = _Json_decodePrim(function(value) {
	return (typeof value === 'boolean')
		? $elm$core$Result$Ok(value)
		: _Json_expecting('a BOOL', value);
});

var _Json_decodeFloat = _Json_decodePrim(function(value) {
	return (typeof value === 'number')
		? $elm$core$Result$Ok(value)
		: _Json_expecting('a FLOAT', value);
});

var _Json_decodeValue = _Json_decodePrim(function(value) {
	return $elm$core$Result$Ok(_Json_wrap(value));
});

var _Json_decodeString = _Json_decodePrim(function(value) {
	return (typeof value === 'string')
		? $elm$core$Result$Ok(value)
		: (value instanceof String)
			? $elm$core$Result$Ok(value + '')
			: _Json_expecting('a STRING', value);
});

function _Json_decodeList(decoder) { return { $: 3, b: decoder }; }
function _Json_decodeArray(decoder) { return { $: 4, b: decoder }; }

function _Json_decodeNull(value) { return { $: 5, c: value }; }

var _Json_decodeField = F2(function(field, decoder)
{
	return {
		$: 6,
		d: field,
		b: decoder
	};
});

var _Json_decodeIndex = F2(function(index, decoder)
{
	return {
		$: 7,
		e: index,
		b: decoder
	};
});

function _Json_decodeKeyValuePairs(decoder)
{
	return {
		$: 8,
		b: decoder
	};
}

function _Json_mapMany(f, decoders)
{
	return {
		$: 9,
		f: f,
		g: decoders
	};
}

var _Json_andThen = F2(function(callback, decoder)
{
	return {
		$: 10,
		b: decoder,
		h: callback
	};
});

function _Json_oneOf(decoders)
{
	return {
		$: 11,
		g: decoders
	};
}


// DECODING OBJECTS

var _Json_map1 = F2(function(f, d1)
{
	return _Json_mapMany(f, [d1]);
});

var _Json_map2 = F3(function(f, d1, d2)
{
	return _Json_mapMany(f, [d1, d2]);
});

var _Json_map3 = F4(function(f, d1, d2, d3)
{
	return _Json_mapMany(f, [d1, d2, d3]);
});

var _Json_map4 = F5(function(f, d1, d2, d3, d4)
{
	return _Json_mapMany(f, [d1, d2, d3, d4]);
});

var _Json_map5 = F6(function(f, d1, d2, d3, d4, d5)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5]);
});

var _Json_map6 = F7(function(f, d1, d2, d3, d4, d5, d6)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5, d6]);
});

var _Json_map7 = F8(function(f, d1, d2, d3, d4, d5, d6, d7)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5, d6, d7]);
});

var _Json_map8 = F9(function(f, d1, d2, d3, d4, d5, d6, d7, d8)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5, d6, d7, d8]);
});


// DECODE

var _Json_runOnString = F2(function(decoder, string)
{
	try
	{
		var value = JSON.parse(string);
		return _Json_runHelp(decoder, value);
	}
	catch (e)
	{
		return $elm$core$Result$Err(A2($elm$json$Json$Decode$Failure, 'This is not valid JSON! ' + e.message, _Json_wrap(string)));
	}
});

var _Json_run = F2(function(decoder, value)
{
	return _Json_runHelp(decoder, _Json_unwrap(value));
});

function _Json_runHelp(decoder, value)
{
	switch (decoder.$)
	{
		case 2:
			return decoder.b(value);

		case 5:
			return (value === null)
				? $elm$core$Result$Ok(decoder.c)
				: _Json_expecting('null', value);

		case 3:
			if (!_Json_isArray(value))
			{
				return _Json_expecting('a LIST', value);
			}
			return _Json_runArrayDecoder(decoder.b, value, _List_fromArray);

		case 4:
			if (!_Json_isArray(value))
			{
				return _Json_expecting('an ARRAY', value);
			}
			return _Json_runArrayDecoder(decoder.b, value, _Json_toElmArray);

		case 6:
			var field = decoder.d;
			if (typeof value !== 'object' || value === null || !(field in value))
			{
				return _Json_expecting('an OBJECT with a field named `' + field + '`', value);
			}
			var result = _Json_runHelp(decoder.b, value[field]);
			return ($elm$core$Result$isOk(result)) ? result : $elm$core$Result$Err(A2($elm$json$Json$Decode$Field, field, result.a));

		case 7:
			var index = decoder.e;
			if (!_Json_isArray(value))
			{
				return _Json_expecting('an ARRAY', value);
			}
			if (index >= value.length)
			{
				return _Json_expecting('a LONGER array. Need index ' + index + ' but only see ' + value.length + ' entries', value);
			}
			var result = _Json_runHelp(decoder.b, value[index]);
			return ($elm$core$Result$isOk(result)) ? result : $elm$core$Result$Err(A2($elm$json$Json$Decode$Index, index, result.a));

		case 8:
			if (typeof value !== 'object' || value === null || _Json_isArray(value))
			{
				return _Json_expecting('an OBJECT', value);
			}

			var keyValuePairs = _List_Nil;
			// TODO test perf of Object.keys and switch when support is good enough
			for (var key in value)
			{
				if (Object.prototype.hasOwnProperty.call(value, key))
				{
					var result = _Json_runHelp(decoder.b, value[key]);
					if (!$elm$core$Result$isOk(result))
					{
						return $elm$core$Result$Err(A2($elm$json$Json$Decode$Field, key, result.a));
					}
					keyValuePairs = _List_Cons(_Utils_Tuple2(key, result.a), keyValuePairs);
				}
			}
			return $elm$core$Result$Ok($elm$core$List$reverse(keyValuePairs));

		case 9:
			var answer = decoder.f;
			var decoders = decoder.g;
			for (var i = 0; i < decoders.length; i++)
			{
				var result = _Json_runHelp(decoders[i], value);
				if (!$elm$core$Result$isOk(result))
				{
					return result;
				}
				answer = answer(result.a);
			}
			return $elm$core$Result$Ok(answer);

		case 10:
			var result = _Json_runHelp(decoder.b, value);
			return (!$elm$core$Result$isOk(result))
				? result
				: _Json_runHelp(decoder.h(result.a), value);

		case 11:
			var errors = _List_Nil;
			for (var temp = decoder.g; temp.b; temp = temp.b) // WHILE_CONS
			{
				var result = _Json_runHelp(temp.a, value);
				if ($elm$core$Result$isOk(result))
				{
					return result;
				}
				errors = _List_Cons(result.a, errors);
			}
			return $elm$core$Result$Err($elm$json$Json$Decode$OneOf($elm$core$List$reverse(errors)));

		case 1:
			return $elm$core$Result$Err(A2($elm$json$Json$Decode$Failure, decoder.a, _Json_wrap(value)));

		case 0:
			return $elm$core$Result$Ok(decoder.a);
	}
}

function _Json_runArrayDecoder(decoder, value, toElmValue)
{
	var len = value.length;
	var array = new Array(len);
	for (var i = 0; i < len; i++)
	{
		var result = _Json_runHelp(decoder, value[i]);
		if (!$elm$core$Result$isOk(result))
		{
			return $elm$core$Result$Err(A2($elm$json$Json$Decode$Index, i, result.a));
		}
		array[i] = result.a;
	}
	return $elm$core$Result$Ok(toElmValue(array));
}

function _Json_isArray(value)
{
	return Array.isArray(value) || (typeof FileList !== 'undefined' && value instanceof FileList);
}

function _Json_toElmArray(array)
{
	return A2($elm$core$Array$initialize, array.length, function(i) { return array[i]; });
}

function _Json_expecting(type, value)
{
	return $elm$core$Result$Err(A2($elm$json$Json$Decode$Failure, 'Expecting ' + type, _Json_wrap(value)));
}


// EQUALITY

function _Json_equality(x, y)
{
	if (x === y)
	{
		return true;
	}

	if (x.$ !== y.$)
	{
		return false;
	}

	switch (x.$)
	{
		case 0:
		case 1:
			return x.a === y.a;

		case 2:
			return x.b === y.b;

		case 5:
			return x.c === y.c;

		case 3:
		case 4:
		case 8:
			return _Json_equality(x.b, y.b);

		case 6:
			return x.d === y.d && _Json_equality(x.b, y.b);

		case 7:
			return x.e === y.e && _Json_equality(x.b, y.b);

		case 9:
			return x.f === y.f && _Json_listEquality(x.g, y.g);

		case 10:
			return x.h === y.h && _Json_equality(x.b, y.b);

		case 11:
			return _Json_listEquality(x.g, y.g);
	}
}

function _Json_listEquality(aDecoders, bDecoders)
{
	var len = aDecoders.length;
	if (len !== bDecoders.length)
	{
		return false;
	}
	for (var i = 0; i < len; i++)
	{
		if (!_Json_equality(aDecoders[i], bDecoders[i]))
		{
			return false;
		}
	}
	return true;
}


// ENCODE

var _Json_encode = F2(function(indentLevel, value)
{
	return JSON.stringify(_Json_unwrap(value), null, indentLevel) + '';
});

function _Json_wrap_UNUSED(value) { return { $: 0, a: value }; }
function _Json_unwrap_UNUSED(value) { return value.a; }

function _Json_wrap(value) { return value; }
function _Json_unwrap(value) { return value; }

function _Json_emptyArray() { return []; }
function _Json_emptyObject() { return {}; }

var _Json_addField = F3(function(key, value, object)
{
	var unwrapped = _Json_unwrap(value);
	if (!(key === 'toJSON' && typeof unwrapped === 'function'))
	{
		object[key] = unwrapped;
	}
	return object;
});

function _Json_addEntry(func)
{
	return F2(function(entry, array)
	{
		array.push(_Json_unwrap(func(entry)));
		return array;
	});
}

var _Json_encodeNull = _Json_wrap(null);



// TASKS

function _Scheduler_succeed(value)
{
	return {
		$: 0,
		a: value
	};
}

function _Scheduler_fail(error)
{
	return {
		$: 1,
		a: error
	};
}

function _Scheduler_binding(callback)
{
	return {
		$: 2,
		b: callback,
		c: null
	};
}

var _Scheduler_andThen = F2(function(callback, task)
{
	return {
		$: 3,
		b: callback,
		d: task
	};
});

var _Scheduler_onError = F2(function(callback, task)
{
	return {
		$: 4,
		b: callback,
		d: task
	};
});

function _Scheduler_receive(callback)
{
	return {
		$: 5,
		b: callback
	};
}


// PROCESSES

var _Scheduler_guid = 0;

function _Scheduler_rawSpawn(task)
{
	var proc = {
		$: 0,
		e: _Scheduler_guid++,
		f: task,
		g: null,
		h: []
	};

	_Scheduler_enqueue(proc);

	return proc;
}

function _Scheduler_spawn(task)
{
	return _Scheduler_binding(function(callback) {
		callback(_Scheduler_succeed(_Scheduler_rawSpawn(task)));
	});
}

function _Scheduler_rawSend(proc, msg)
{
	proc.h.push(msg);
	_Scheduler_enqueue(proc);
}

var _Scheduler_send = F2(function(proc, msg)
{
	return _Scheduler_binding(function(callback) {
		_Scheduler_rawSend(proc, msg);
		callback(_Scheduler_succeed(_Utils_Tuple0));
	});
});

function _Scheduler_kill(proc)
{
	return _Scheduler_binding(function(callback) {
		var task = proc.f;
		if (task.$ === 2 && task.c)
		{
			task.c();
		}

		proc.f = null;

		callback(_Scheduler_succeed(_Utils_Tuple0));
	});
}


/* STEP PROCESSES

type alias Process =
  { $ : tag
  , id : unique_id
  , root : Task
  , stack : null | { $: SUCCEED | FAIL, a: callback, b: stack }
  , mailbox : [msg]
  }

*/


var _Scheduler_working = false;
var _Scheduler_queue = [];


function _Scheduler_enqueue(proc)
{
	_Scheduler_queue.push(proc);
	if (_Scheduler_working)
	{
		return;
	}
	_Scheduler_working = true;
	while (proc = _Scheduler_queue.shift())
	{
		_Scheduler_step(proc);
	}
	_Scheduler_working = false;
}


function _Scheduler_step(proc)
{
	while (proc.f)
	{
		var rootTag = proc.f.$;
		if (rootTag === 0 || rootTag === 1)
		{
			while (proc.g && proc.g.$ !== rootTag)
			{
				proc.g = proc.g.i;
			}
			if (!proc.g)
			{
				return;
			}
			proc.f = proc.g.b(proc.f.a);
			proc.g = proc.g.i;
		}
		else if (rootTag === 2)
		{
			proc.f.c = proc.f.b(function(newRoot) {
				proc.f = newRoot;
				_Scheduler_enqueue(proc);
			});
			return;
		}
		else if (rootTag === 5)
		{
			if (proc.h.length === 0)
			{
				return;
			}
			proc.f = proc.f.b(proc.h.shift());
		}
		else // if (rootTag === 3 || rootTag === 4)
		{
			proc.g = {
				$: rootTag === 3 ? 0 : 1,
				b: proc.f.b,
				i: proc.g
			};
			proc.f = proc.f.d;
		}
	}
}



function _Process_sleep(time)
{
	return _Scheduler_binding(function(callback) {
		var id = setTimeout(function() {
			callback(_Scheduler_succeed(_Utils_Tuple0));
		}, time);

		return function() { clearTimeout(id); };
	});
}




// PROGRAMS


var _Platform_worker = F4(function(impl, flagDecoder, debugMetadata, args)
{
	return _Platform_initialize(
		flagDecoder,
		args,
		impl.aK,
		impl.aS,
		impl.aQ,
		function() { return function() {} }
	);
});



// INITIALIZE A PROGRAM


function _Platform_initialize(flagDecoder, args, init, update, subscriptions, stepperBuilder)
{
	var result = A2(_Json_run, flagDecoder, _Json_wrap(args ? args['flags'] : undefined));
	$elm$core$Result$isOk(result) || _Debug_crash(2 /**_UNUSED/, _Json_errorToString(result.a) /**/);
	var managers = {};
	var initPair = init(result.a);
	var model = initPair.a;
	var stepper = stepperBuilder(sendToApp, model);
	var ports = _Platform_setupEffects(managers, sendToApp);

	function sendToApp(msg, viewMetadata)
	{
		var pair = A2(update, msg, model);
		stepper(model = pair.a, viewMetadata);
		_Platform_enqueueEffects(managers, pair.b, subscriptions(model));
	}

	_Platform_enqueueEffects(managers, initPair.b, subscriptions(model));

	return ports ? { ports: ports } : {};
}



// TRACK PRELOADS
//
// This is used by code in elm/browser and elm/http
// to register any HTTP requests that are triggered by init.
//


var _Platform_preload;


function _Platform_registerPreload(url)
{
	_Platform_preload.add(url);
}



// EFFECT MANAGERS


var _Platform_effectManagers = {};


function _Platform_setupEffects(managers, sendToApp)
{
	var ports;

	// setup all necessary effect managers
	for (var key in _Platform_effectManagers)
	{
		var manager = _Platform_effectManagers[key];

		if (manager.a)
		{
			ports = ports || {};
			ports[key] = manager.a(key, sendToApp);
		}

		managers[key] = _Platform_instantiateManager(manager, sendToApp);
	}

	return ports;
}


function _Platform_createManager(init, onEffects, onSelfMsg, cmdMap, subMap)
{
	return {
		b: init,
		c: onEffects,
		d: onSelfMsg,
		e: cmdMap,
		f: subMap
	};
}


function _Platform_instantiateManager(info, sendToApp)
{
	var router = {
		g: sendToApp,
		h: undefined
	};

	var onEffects = info.c;
	var onSelfMsg = info.d;
	var cmdMap = info.e;
	var subMap = info.f;

	function loop(state)
	{
		return A2(_Scheduler_andThen, loop, _Scheduler_receive(function(msg)
		{
			var value = msg.a;

			if (msg.$ === 0)
			{
				return A3(onSelfMsg, router, value, state);
			}

			return cmdMap && subMap
				? A4(onEffects, router, value.i, value.j, state)
				: A3(onEffects, router, cmdMap ? value.i : value.j, state);
		}));
	}

	return router.h = _Scheduler_rawSpawn(A2(_Scheduler_andThen, loop, info.b));
}



// ROUTING


var _Platform_sendToApp = F2(function(router, msg)
{
	return _Scheduler_binding(function(callback)
	{
		router.g(msg);
		callback(_Scheduler_succeed(_Utils_Tuple0));
	});
});


var _Platform_sendToSelf = F2(function(router, msg)
{
	return A2(_Scheduler_send, router.h, {
		$: 0,
		a: msg
	});
});



// BAGS


function _Platform_leaf(home)
{
	return function(value)
	{
		return {
			$: 1,
			k: home,
			l: value
		};
	};
}


function _Platform_batch(list)
{
	return {
		$: 2,
		m: list
	};
}


var _Platform_map = F2(function(tagger, bag)
{
	return {
		$: 3,
		n: tagger,
		o: bag
	}
});



// PIPE BAGS INTO EFFECT MANAGERS
//
// Effects must be queued!
//
// Say your init contains a synchronous command, like Time.now or Time.here
//
//   - This will produce a batch of effects (FX_1)
//   - The synchronous task triggers the subsequent `update` call
//   - This will produce a batch of effects (FX_2)
//
// If we just start dispatching FX_2, subscriptions from FX_2 can be processed
// before subscriptions from FX_1. No good! Earlier versions of this code had
// this problem, leading to these reports:
//
//   https://github.com/elm/core/issues/980
//   https://github.com/elm/core/pull/981
//   https://github.com/elm/compiler/issues/1776
//
// The queue is necessary to avoid ordering issues for synchronous commands.


// Why use true/false here? Why not just check the length of the queue?
// The goal is to detect "are we currently dispatching effects?" If we
// are, we need to bail and let the ongoing while loop handle things.
//
// Now say the queue has 1 element. When we dequeue the final element,
// the queue will be empty, but we are still actively dispatching effects.
// So you could get queue jumping in a really tricky category of cases.
//
var _Platform_effectsQueue = [];
var _Platform_effectsActive = false;


function _Platform_enqueueEffects(managers, cmdBag, subBag)
{
	_Platform_effectsQueue.push({ p: managers, q: cmdBag, r: subBag });

	if (_Platform_effectsActive) return;

	_Platform_effectsActive = true;
	for (var fx; fx = _Platform_effectsQueue.shift(); )
	{
		_Platform_dispatchEffects(fx.p, fx.q, fx.r);
	}
	_Platform_effectsActive = false;
}


function _Platform_dispatchEffects(managers, cmdBag, subBag)
{
	var effectsDict = {};
	_Platform_gatherEffects(true, cmdBag, effectsDict, null);
	_Platform_gatherEffects(false, subBag, effectsDict, null);

	for (var home in managers)
	{
		_Scheduler_rawSend(managers[home], {
			$: 'fx',
			a: effectsDict[home] || { i: _List_Nil, j: _List_Nil }
		});
	}
}


function _Platform_gatherEffects(isCmd, bag, effectsDict, taggers)
{
	switch (bag.$)
	{
		case 1:
			var home = bag.k;
			var effect = _Platform_toEffect(isCmd, home, taggers, bag.l);
			effectsDict[home] = _Platform_insert(isCmd, effect, effectsDict[home]);
			return;

		case 2:
			for (var list = bag.m; list.b; list = list.b) // WHILE_CONS
			{
				_Platform_gatherEffects(isCmd, list.a, effectsDict, taggers);
			}
			return;

		case 3:
			_Platform_gatherEffects(isCmd, bag.o, effectsDict, {
				s: bag.n,
				t: taggers
			});
			return;
	}
}


function _Platform_toEffect(isCmd, home, taggers, value)
{
	function applyTaggers(x)
	{
		for (var temp = taggers; temp; temp = temp.t)
		{
			x = temp.s(x);
		}
		return x;
	}

	var map = isCmd
		? _Platform_effectManagers[home].e
		: _Platform_effectManagers[home].f;

	return A2(map, applyTaggers, value)
}


function _Platform_insert(isCmd, newEffect, effects)
{
	effects = effects || { i: _List_Nil, j: _List_Nil };

	isCmd
		? (effects.i = _List_Cons(newEffect, effects.i))
		: (effects.j = _List_Cons(newEffect, effects.j));

	return effects;
}



// PORTS


function _Platform_checkPortName(name)
{
	if (_Platform_effectManagers[name])
	{
		_Debug_crash(3, name)
	}
}



// OUTGOING PORTS


function _Platform_outgoingPort(name, converter)
{
	_Platform_checkPortName(name);
	_Platform_effectManagers[name] = {
		e: _Platform_outgoingPortMap,
		u: converter,
		a: _Platform_setupOutgoingPort
	};
	return _Platform_leaf(name);
}


var _Platform_outgoingPortMap = F2(function(tagger, value) { return value; });


function _Platform_setupOutgoingPort(name)
{
	var subs = [];
	var converter = _Platform_effectManagers[name].u;

	// CREATE MANAGER

	var init = _Process_sleep(0);

	_Platform_effectManagers[name].b = init;
	_Platform_effectManagers[name].c = F3(function(router, cmdList, state)
	{
		for ( ; cmdList.b; cmdList = cmdList.b) // WHILE_CONS
		{
			// grab a separate reference to subs in case unsubscribe is called
			var currentSubs = subs;
			var value = _Json_unwrap(converter(cmdList.a));
			for (var i = 0; i < currentSubs.length; i++)
			{
				currentSubs[i](value);
			}
		}
		return init;
	});

	// PUBLIC API

	function subscribe(callback)
	{
		subs.push(callback);
	}

	function unsubscribe(callback)
	{
		// copy subs into a new array in case unsubscribe is called within a
		// subscribed callback
		subs = subs.slice();
		var index = subs.indexOf(callback);
		if (index >= 0)
		{
			subs.splice(index, 1);
		}
	}

	return {
		subscribe: subscribe,
		unsubscribe: unsubscribe
	};
}



// INCOMING PORTS


function _Platform_incomingPort(name, converter)
{
	_Platform_checkPortName(name);
	_Platform_effectManagers[name] = {
		f: _Platform_incomingPortMap,
		u: converter,
		a: _Platform_setupIncomingPort
	};
	return _Platform_leaf(name);
}


var _Platform_incomingPortMap = F2(function(tagger, finalTagger)
{
	return function(value)
	{
		return tagger(finalTagger(value));
	};
});


function _Platform_setupIncomingPort(name, sendToApp)
{
	var subs = _List_Nil;
	var converter = _Platform_effectManagers[name].u;

	// CREATE MANAGER

	var init = _Scheduler_succeed(null);

	_Platform_effectManagers[name].b = init;
	_Platform_effectManagers[name].c = F3(function(router, subList, state)
	{
		subs = subList;
		return init;
	});

	// PUBLIC API

	function send(incomingValue)
	{
		var result = A2(_Json_run, converter, _Json_wrap(incomingValue));

		$elm$core$Result$isOk(result) || _Debug_crash(4, name, result.a);

		var value = result.a;
		for (var temp = subs; temp.b; temp = temp.b) // WHILE_CONS
		{
			sendToApp(temp.a(value));
		}
	}

	return { send: send };
}



// EXPORT ELM MODULES
//
// Have DEBUG and PROD versions so that we can (1) give nicer errors in
// debug mode and (2) not pay for the bits needed for that in prod mode.
//


function _Platform_export(exports)
{
	scope['Elm']
		? _Platform_mergeExportsProd(scope['Elm'], exports)
		: scope['Elm'] = exports;
}


function _Platform_mergeExportsProd(obj, exports)
{
	for (var name in exports)
	{
		(name in obj)
			? (name == 'init')
				? _Debug_crash(6)
				: _Platform_mergeExportsProd(obj[name], exports[name])
			: (obj[name] = exports[name]);
	}
}


function _Platform_export_UNUSED(exports)
{
	scope['Elm']
		? _Platform_mergeExportsDebug('Elm', scope['Elm'], exports)
		: scope['Elm'] = exports;
}


function _Platform_mergeExportsDebug(moduleName, obj, exports)
{
	for (var name in exports)
	{
		(name in obj)
			? (name == 'init')
				? _Debug_crash(6, moduleName)
				: _Platform_mergeExportsDebug(moduleName + '.' + name, obj[name], exports[name])
			: (obj[name] = exports[name]);
	}
}




// HELPERS


var _VirtualDom_divertHrefToApp;

var _VirtualDom_doc = typeof document !== 'undefined' ? document : {};


function _VirtualDom_appendChild(parent, child)
{
	parent.appendChild(child);
}

var _VirtualDom_init = F4(function(virtualNode, flagDecoder, debugMetadata, args)
{
	// NOTE: this function needs _Platform_export available to work

	/**/
	var node = args['node'];
	//*/
	/**_UNUSED/
	var node = args && args['node'] ? args['node'] : _Debug_crash(0);
	//*/

	node.parentNode.replaceChild(
		_VirtualDom_render(virtualNode, function() {}),
		node
	);

	return {};
});



// TEXT


function _VirtualDom_text(string)
{
	return {
		$: 0,
		a: string
	};
}



// NODE


var _VirtualDom_nodeNS = F2(function(namespace, tag)
{
	return F2(function(factList, kidList)
	{
		for (var kids = [], descendantsCount = 0; kidList.b; kidList = kidList.b) // WHILE_CONS
		{
			var kid = kidList.a;
			descendantsCount += (kid.b || 0);
			kids.push(kid);
		}
		descendantsCount += kids.length;

		return {
			$: 1,
			c: tag,
			d: _VirtualDom_organizeFacts(factList),
			e: kids,
			f: namespace,
			b: descendantsCount
		};
	});
});


var _VirtualDom_node = _VirtualDom_nodeNS(undefined);



// KEYED NODE


var _VirtualDom_keyedNodeNS = F2(function(namespace, tag)
{
	return F2(function(factList, kidList)
	{
		for (var kids = [], descendantsCount = 0; kidList.b; kidList = kidList.b) // WHILE_CONS
		{
			var kid = kidList.a;
			descendantsCount += (kid.b.b || 0);
			kids.push(kid);
		}
		descendantsCount += kids.length;

		return {
			$: 2,
			c: tag,
			d: _VirtualDom_organizeFacts(factList),
			e: kids,
			f: namespace,
			b: descendantsCount
		};
	});
});


var _VirtualDom_keyedNode = _VirtualDom_keyedNodeNS(undefined);



// CUSTOM


function _VirtualDom_custom(factList, model, render, diff)
{
	return {
		$: 3,
		d: _VirtualDom_organizeFacts(factList),
		g: model,
		h: render,
		i: diff
	};
}



// MAP


var _VirtualDom_map = F2(function(tagger, node)
{
	return {
		$: 4,
		j: tagger,
		k: node,
		b: 1 + (node.b || 0)
	};
});



// LAZY


function _VirtualDom_thunk(refs, thunk)
{
	return {
		$: 5,
		l: refs,
		m: thunk,
		k: undefined
	};
}

var _VirtualDom_lazy = F2(function(func, a)
{
	return _VirtualDom_thunk([func, a], function() {
		return func(a);
	});
});

var _VirtualDom_lazy2 = F3(function(func, a, b)
{
	return _VirtualDom_thunk([func, a, b], function() {
		return A2(func, a, b);
	});
});

var _VirtualDom_lazy3 = F4(function(func, a, b, c)
{
	return _VirtualDom_thunk([func, a, b, c], function() {
		return A3(func, a, b, c);
	});
});

var _VirtualDom_lazy4 = F5(function(func, a, b, c, d)
{
	return _VirtualDom_thunk([func, a, b, c, d], function() {
		return A4(func, a, b, c, d);
	});
});

var _VirtualDom_lazy5 = F6(function(func, a, b, c, d, e)
{
	return _VirtualDom_thunk([func, a, b, c, d, e], function() {
		return A5(func, a, b, c, d, e);
	});
});

var _VirtualDom_lazy6 = F7(function(func, a, b, c, d, e, f)
{
	return _VirtualDom_thunk([func, a, b, c, d, e, f], function() {
		return A6(func, a, b, c, d, e, f);
	});
});

var _VirtualDom_lazy7 = F8(function(func, a, b, c, d, e, f, g)
{
	return _VirtualDom_thunk([func, a, b, c, d, e, f, g], function() {
		return A7(func, a, b, c, d, e, f, g);
	});
});

var _VirtualDom_lazy8 = F9(function(func, a, b, c, d, e, f, g, h)
{
	return _VirtualDom_thunk([func, a, b, c, d, e, f, g, h], function() {
		return A8(func, a, b, c, d, e, f, g, h);
	});
});



// FACTS


var _VirtualDom_on = F2(function(key, handler)
{
	return {
		$: 'a0',
		n: key,
		o: handler
	};
});
var _VirtualDom_style = F2(function(key, value)
{
	return {
		$: 'a1',
		n: key,
		o: value
	};
});
var _VirtualDom_property = F2(function(key, value)
{
	return {
		$: 'a2',
		n: key,
		o: value
	};
});
var _VirtualDom_attribute = F2(function(key, value)
{
	return {
		$: 'a3',
		n: key,
		o: value
	};
});
var _VirtualDom_attributeNS = F3(function(namespace, key, value)
{
	return {
		$: 'a4',
		n: key,
		o: { f: namespace, o: value }
	};
});



// XSS ATTACK VECTOR CHECKS
//
// For some reason, tabs can appear in href protocols and it still works.
// So '\tjava\tSCRIPT:alert("!!!")' and 'javascript:alert("!!!")' are the same
// in practice. That is why _VirtualDom_RE_js and _VirtualDom_RE_js_html look
// so freaky.
//
// Pulling the regular expressions out to the top level gives a slight speed
// boost in small benchmarks (4-10%) but hoisting values to reduce allocation
// can be unpredictable in large programs where JIT may have a harder time with
// functions are not fully self-contained. The benefit is more that the js and
// js_html ones are so weird that I prefer to see them near each other.


var _VirtualDom_RE_script = /(^|:)script$/i;
var _VirtualDom_RE_on_formAction = /^(on|formAction$)/i;
var _VirtualDom_RE_js = /^[\0-\x20\s]*j\s*a\s*v\s*a\s*s\s*c\s*r\s*i\s*p\s*t\s*:/i;
var _VirtualDom_RE_js_html = /^[\0-\x20\s]*(j\s*a\s*v\s*a\s*s\s*c\s*r\s*i\s*p\s*t\s*:|d\s*a\s*t\s*a\s*:\s*t\s*e\s*x\s*t\s*\/\s*h\s*t\s*m\s*l\s*(,|;))/i;


function _VirtualDom_noScript(tag)
{
	return _VirtualDom_RE_script.test(tag) ? 'p' : tag;
}

function _VirtualDom_noOnOrFormAction(key)
{
	return _VirtualDom_RE_on_formAction.test(key) ? 'data-' + key : key;
}

function _VirtualDom_noInnerHtmlOrFormAction(key)
{
	return key == 'innerHTML' || key == 'outerHTML' || key == 'formAction' || key == '\x5F_proto_\x5F' ? 'data-' + key : key;
}

function _VirtualDom_noJavaScriptUri(value)
{
	return _VirtualDom_RE_js.test(value)
		? /**/''//*//**_UNUSED/'javascript:alert("This is an XSS vector. Please use ports or web components instead.")'//*/
		: value;
}

function _VirtualDom_noJavaScriptOrHtmlUri(value)
{
	return _VirtualDom_RE_js_html.test(value)
		? /**/''//*//**_UNUSED/'javascript:alert("This is an XSS vector. Please use ports or web components instead.")'//*/
		: value;
}

function _VirtualDom_noJavaScriptOrHtmlJson(value)
{
	return (
		(typeof _Json_unwrap(value) === 'string' && _VirtualDom_RE_js_html.test(_Json_unwrap(value)))
		||
		(Array.isArray(_Json_unwrap(value)) && _VirtualDom_RE_js_html.test(String(_Json_unwrap(value))))
	)
		? _Json_wrap(
			/**/''//*//**_UNUSED/'javascript:alert("This is an XSS vector. Please use ports or web components instead.")'//*/
		) : value;
}



// MAP FACTS


var _VirtualDom_mapAttribute = F2(function(func, attr)
{
	return (attr.$ === 'a0')
		? A2(_VirtualDom_on, attr.n, _VirtualDom_mapHandler(func, attr.o))
		: attr;
});

function _VirtualDom_mapHandler(func, handler)
{
	var tag = $elm$virtual_dom$VirtualDom$toHandlerInt(handler);

	// 0 = Normal
	// 1 = MayStopPropagation
	// 2 = MayPreventDefault
	// 3 = Custom

	return {
		$: handler.$,
		a:
			!tag
				? A2($elm$json$Json$Decode$map, func, handler.a)
				:
			A3($elm$json$Json$Decode$map2,
				tag < 3
					? _VirtualDom_mapEventTuple
					: _VirtualDom_mapEventRecord,
				$elm$json$Json$Decode$succeed(func),
				handler.a
			)
	};
}

var _VirtualDom_mapEventTuple = F2(function(func, tuple)
{
	return _Utils_Tuple2(func(tuple.a), tuple.b);
});

var _VirtualDom_mapEventRecord = F2(function(func, record)
{
	return {
		t: func(record.t),
		X: record.X,
		U: record.U
	}
});



// ORGANIZE FACTS


function _VirtualDom_organizeFacts(factList)
{
	for (var facts = {}; factList.b; factList = factList.b) // WHILE_CONS
	{
		var entry = factList.a;

		var tag = entry.$;
		var key = entry.n;
		var value = entry.o;

		if (tag === 'a2')
		{
			(key === 'className')
				? _VirtualDom_addClass(facts, key, _Json_unwrap(value))
				: facts[key] = _Json_unwrap(value);

			continue;
		}

		var subFacts = facts[tag] || (facts[tag] = {});
		(tag === 'a3' && key === 'class')
			? _VirtualDom_addClass(subFacts, key, value)
			: subFacts[key] = value;
	}

	return facts;
}

function _VirtualDom_addClass(object, key, newClass)
{
	var classes = object[key];
	object[key] = classes ? classes + ' ' + newClass : newClass;
}



// RENDER


function _VirtualDom_render(vNode, eventNode)
{
	var tag = vNode.$;

	if (tag === 5)
	{
		return _VirtualDom_render(vNode.k || (vNode.k = vNode.m()), eventNode);
	}

	if (tag === 0)
	{
		return _VirtualDom_doc.createTextNode(vNode.a);
	}

	if (tag === 4)
	{
		var subNode = vNode.k;
		var tagger = vNode.j;

		while (subNode.$ === 4)
		{
			typeof tagger !== 'object'
				? tagger = [tagger, subNode.j]
				: tagger.push(subNode.j);

			subNode = subNode.k;
		}

		var subEventRoot = { j: tagger, p: eventNode };
		var domNode = _VirtualDom_render(subNode, subEventRoot);
		domNode.elm_event_node_ref = subEventRoot;
		return domNode;
	}

	if (tag === 3)
	{
		var domNode = vNode.h(vNode.g);
		_VirtualDom_applyFacts(domNode, eventNode, vNode.d);
		return domNode;
	}

	// at this point `tag` must be 1 or 2

	var domNode = vNode.f
		? _VirtualDom_doc.createElementNS(vNode.f, vNode.c)
		: _VirtualDom_doc.createElement(vNode.c);

	if (_VirtualDom_divertHrefToApp && vNode.c == 'a')
	{
		domNode.addEventListener('click', _VirtualDom_divertHrefToApp(domNode));
	}

	_VirtualDom_applyFacts(domNode, eventNode, vNode.d);

	for (var kids = vNode.e, i = 0; i < kids.length; i++)
	{
		_VirtualDom_appendChild(domNode, _VirtualDom_render(tag === 1 ? kids[i] : kids[i].b, eventNode));
	}

	return domNode;
}



// APPLY FACTS


function _VirtualDom_applyFacts(domNode, eventNode, facts)
{
	for (var key in facts)
	{
		var value = facts[key];

		key === 'a1'
			? _VirtualDom_applyStyles(domNode, value)
			:
		key === 'a0'
			? _VirtualDom_applyEvents(domNode, eventNode, value)
			:
		key === 'a3'
			? _VirtualDom_applyAttrs(domNode, value)
			:
		key === 'a4'
			? _VirtualDom_applyAttrsNS(domNode, value)
			:
		((key !== 'value' && key !== 'checked') || domNode[key] !== value) && (domNode[key] = value);
	}
}



// APPLY STYLES


function _VirtualDom_applyStyles(domNode, styles)
{
	var domNodeStyle = domNode.style;

	for (var key in styles)
	{
		domNodeStyle[key] = styles[key];
	}
}



// APPLY ATTRS


function _VirtualDom_applyAttrs(domNode, attrs)
{
	for (var key in attrs)
	{
		var value = attrs[key];
		typeof value !== 'undefined'
			? domNode.setAttribute(key, value)
			: domNode.removeAttribute(key);
	}
}



// APPLY NAMESPACED ATTRS


function _VirtualDom_applyAttrsNS(domNode, nsAttrs)
{
	for (var key in nsAttrs)
	{
		var pair = nsAttrs[key];
		var namespace = pair.f;
		var value = pair.o;

		typeof value !== 'undefined'
			? domNode.setAttributeNS(namespace, key, value)
			: domNode.removeAttributeNS(namespace, key);
	}
}



// APPLY EVENTS


function _VirtualDom_applyEvents(domNode, eventNode, events)
{
	var allCallbacks = domNode.elmFs || (domNode.elmFs = {});

	for (var key in events)
	{
		var newHandler = events[key];
		var oldCallback = allCallbacks[key];

		if (!newHandler)
		{
			domNode.removeEventListener(key, oldCallback);
			allCallbacks[key] = undefined;
			continue;
		}

		if (oldCallback)
		{
			var oldHandler = oldCallback.q;
			if (oldHandler.$ === newHandler.$)
			{
				oldCallback.q = newHandler;
				continue;
			}
			domNode.removeEventListener(key, oldCallback);
		}

		oldCallback = _VirtualDom_makeCallback(eventNode, newHandler);
		domNode.addEventListener(key, oldCallback,
			_VirtualDom_passiveSupported
			&& { passive: $elm$virtual_dom$VirtualDom$toHandlerInt(newHandler) < 2 }
		);
		allCallbacks[key] = oldCallback;
	}
}



// PASSIVE EVENTS


var _VirtualDom_passiveSupported;

try
{
	window.addEventListener('t', null, Object.defineProperty({}, 'passive', {
		get: function() { _VirtualDom_passiveSupported = true; }
	}));
}
catch(e) {}



// EVENT HANDLERS


function _VirtualDom_makeCallback(eventNode, initialHandler)
{
	function callback(event)
	{
		var handler = callback.q;
		var result = _Json_runHelp(handler.a, event);

		if (!$elm$core$Result$isOk(result))
		{
			return;
		}

		var tag = $elm$virtual_dom$VirtualDom$toHandlerInt(handler);

		// 0 = Normal
		// 1 = MayStopPropagation
		// 2 = MayPreventDefault
		// 3 = Custom

		var value = result.a;
		var message = !tag ? value : tag < 3 ? value.a : value.t;
		var stopPropagation = tag == 1 ? value.b : tag == 3 && value.X;
		var currentEventNode = (
			stopPropagation && event.stopPropagation(),
			(tag == 2 ? value.b : tag == 3 && value.U) && event.preventDefault(),
			eventNode
		);
		var tagger;
		var i;
		while (tagger = currentEventNode.j)
		{
			if (typeof tagger == 'function')
			{
				message = tagger(message);
			}
			else
			{
				for (var i = tagger.length; i--; )
				{
					message = tagger[i](message);
				}
			}
			currentEventNode = currentEventNode.p;
		}
		currentEventNode(message, stopPropagation); // stopPropagation implies isSync
	}

	callback.q = initialHandler;

	return callback;
}

function _VirtualDom_equalEvents(x, y)
{
	return x.$ == y.$ && _Json_equality(x.a, y.a);
}



// DIFF


// TODO: Should we do patches like in iOS?
//
// type Patch
//   = At Int Patch
//   | Batch (List Patch)
//   | Change ...
//
// How could it not be better?
//
function _VirtualDom_diff(x, y)
{
	var patches = [];
	_VirtualDom_diffHelp(x, y, patches, 0);
	return patches;
}


function _VirtualDom_pushPatch(patches, type, index, data)
{
	var patch = {
		$: type,
		r: index,
		s: data,
		t: undefined,
		u: undefined
	};
	patches.push(patch);
	return patch;
}


function _VirtualDom_diffHelp(x, y, patches, index)
{
	if (x === y)
	{
		return;
	}

	var xType = x.$;
	var yType = y.$;

	// Bail if you run into different types of nodes. Implies that the
	// structure has changed significantly and it's not worth a diff.
	if (xType !== yType)
	{
		if (xType === 1 && yType === 2)
		{
			y = _VirtualDom_dekey(y);
			yType = 1;
		}
		else
		{
			_VirtualDom_pushPatch(patches, 0, index, y);
			return;
		}
	}

	// Now we know that both nodes are the same $.
	switch (yType)
	{
		case 5:
			var xRefs = x.l;
			var yRefs = y.l;
			var i = xRefs.length;
			var same = i === yRefs.length;
			while (same && i--)
			{
				same = xRefs[i] === yRefs[i];
			}
			if (same)
			{
				y.k = x.k;
				return;
			}
			y.k = y.m();
			var subPatches = [];
			_VirtualDom_diffHelp(x.k, y.k, subPatches, 0);
			subPatches.length > 0 && _VirtualDom_pushPatch(patches, 1, index, subPatches);
			return;

		case 4:
			// gather nested taggers
			var xTaggers = x.j;
			var yTaggers = y.j;
			var nesting = false;

			var xSubNode = x.k;
			while (xSubNode.$ === 4)
			{
				nesting = true;

				typeof xTaggers !== 'object'
					? xTaggers = [xTaggers, xSubNode.j]
					: xTaggers.push(xSubNode.j);

				xSubNode = xSubNode.k;
			}

			var ySubNode = y.k;
			while (ySubNode.$ === 4)
			{
				nesting = true;

				typeof yTaggers !== 'object'
					? yTaggers = [yTaggers, ySubNode.j]
					: yTaggers.push(ySubNode.j);

				ySubNode = ySubNode.k;
			}

			// Just bail if different numbers of taggers. This implies the
			// structure of the virtual DOM has changed.
			if (nesting && xTaggers.length !== yTaggers.length)
			{
				_VirtualDom_pushPatch(patches, 0, index, y);
				return;
			}

			// check if taggers are "the same"
			if (nesting ? !_VirtualDom_pairwiseRefEqual(xTaggers, yTaggers) : xTaggers !== yTaggers)
			{
				_VirtualDom_pushPatch(patches, 2, index, yTaggers);
			}

			// diff everything below the taggers
			_VirtualDom_diffHelp(xSubNode, ySubNode, patches, index + 1);
			return;

		case 0:
			if (x.a !== y.a)
			{
				_VirtualDom_pushPatch(patches, 3, index, y.a);
			}
			return;

		case 1:
			_VirtualDom_diffNodes(x, y, patches, index, _VirtualDom_diffKids);
			return;

		case 2:
			_VirtualDom_diffNodes(x, y, patches, index, _VirtualDom_diffKeyedKids);
			return;

		case 3:
			if (x.h !== y.h)
			{
				_VirtualDom_pushPatch(patches, 0, index, y);
				return;
			}

			var factsDiff = _VirtualDom_diffFacts(x.d, y.d);
			factsDiff && _VirtualDom_pushPatch(patches, 4, index, factsDiff);

			var patch = y.i(x.g, y.g);
			patch && _VirtualDom_pushPatch(patches, 5, index, patch);

			return;
	}
}

// assumes the incoming arrays are the same length
function _VirtualDom_pairwiseRefEqual(as, bs)
{
	for (var i = 0; i < as.length; i++)
	{
		if (as[i] !== bs[i])
		{
			return false;
		}
	}

	return true;
}

function _VirtualDom_diffNodes(x, y, patches, index, diffKids)
{
	// Bail if obvious indicators have changed. Implies more serious
	// structural changes such that it's not worth it to diff.
	if (x.c !== y.c || x.f !== y.f)
	{
		_VirtualDom_pushPatch(patches, 0, index, y);
		return;
	}

	var factsDiff = _VirtualDom_diffFacts(x.d, y.d);
	factsDiff && _VirtualDom_pushPatch(patches, 4, index, factsDiff);

	diffKids(x, y, patches, index);
}



// DIFF FACTS


// TODO Instead of creating a new diff object, it's possible to just test if
// there *is* a diff. During the actual patch, do the diff again and make the
// modifications directly. This way, there's no new allocations. Worth it?
function _VirtualDom_diffFacts(x, y, category)
{
	var diff;

	// look for changes and removals
	for (var xKey in x)
	{
		if (xKey === 'a1' || xKey === 'a0' || xKey === 'a3' || xKey === 'a4')
		{
			var subDiff = _VirtualDom_diffFacts(x[xKey], y[xKey] || {}, xKey);
			if (subDiff)
			{
				diff = diff || {};
				diff[xKey] = subDiff;
			}
			continue;
		}

		// remove if not in the new facts
		if (!(xKey in y))
		{
			diff = diff || {};
			diff[xKey] =
				!category
					? (typeof x[xKey] === 'string' ? '' : null)
					:
				(category === 'a1')
					? ''
					:
				(category === 'a0' || category === 'a3')
					? undefined
					:
				{ f: x[xKey].f, o: undefined };

			continue;
		}

		var xValue = x[xKey];
		var yValue = y[xKey];

		// reference equal, so don't worry about it
		if (xValue === yValue && xKey !== 'value' && xKey !== 'checked'
			|| category === 'a0' && _VirtualDom_equalEvents(xValue, yValue))
		{
			continue;
		}

		diff = diff || {};
		diff[xKey] = yValue;
	}

	// add new stuff
	for (var yKey in y)
	{
		if (!(yKey in x))
		{
			diff = diff || {};
			diff[yKey] = y[yKey];
		}
	}

	return diff;
}



// DIFF KIDS


function _VirtualDom_diffKids(xParent, yParent, patches, index)
{
	var xKids = xParent.e;
	var yKids = yParent.e;

	var xLen = xKids.length;
	var yLen = yKids.length;

	// FIGURE OUT IF THERE ARE INSERTS OR REMOVALS

	if (xLen > yLen)
	{
		_VirtualDom_pushPatch(patches, 6, index, {
			v: yLen,
			i: xLen - yLen
		});
	}
	else if (xLen < yLen)
	{
		_VirtualDom_pushPatch(patches, 7, index, {
			v: xLen,
			e: yKids
		});
	}

	// PAIRWISE DIFF EVERYTHING ELSE

	for (var minLen = xLen < yLen ? xLen : yLen, i = 0; i < minLen; i++)
	{
		var xKid = xKids[i];
		_VirtualDom_diffHelp(xKid, yKids[i], patches, ++index);
		index += xKid.b || 0;
	}
}



// KEYED DIFF


function _VirtualDom_diffKeyedKids(xParent, yParent, patches, rootIndex)
{
	var localPatches = [];

	var changes = {}; // Dict String Entry
	var inserts = []; // Array { index : Int, entry : Entry }
	// type Entry = { tag : String, vnode : VNode, index : Int, data : _ }

	var xKids = xParent.e;
	var yKids = yParent.e;
	var xLen = xKids.length;
	var yLen = yKids.length;
	var xIndex = 0;
	var yIndex = 0;

	var index = rootIndex;

	while (xIndex < xLen && yIndex < yLen)
	{
		var x = xKids[xIndex];
		var y = yKids[yIndex];

		var xKey = x.a;
		var yKey = y.a;
		var xNode = x.b;
		var yNode = y.b;

		var newMatch = undefined;
		var oldMatch = undefined;

		// check if keys match

		if (xKey === yKey)
		{
			index++;
			_VirtualDom_diffHelp(xNode, yNode, localPatches, index);
			index += xNode.b || 0;

			xIndex++;
			yIndex++;
			continue;
		}

		// look ahead 1 to detect insertions and removals.

		var xNext = xKids[xIndex + 1];
		var yNext = yKids[yIndex + 1];

		if (xNext)
		{
			var xNextKey = xNext.a;
			var xNextNode = xNext.b;
			oldMatch = yKey === xNextKey;
		}

		if (yNext)
		{
			var yNextKey = yNext.a;
			var yNextNode = yNext.b;
			newMatch = xKey === yNextKey;
		}


		// swap x and y
		if (newMatch && oldMatch)
		{
			index++;
			_VirtualDom_diffHelp(xNode, yNextNode, localPatches, index);
			_VirtualDom_insertNode(changes, localPatches, xKey, yNode, yIndex, inserts);
			index += xNode.b || 0;

			index++;
			_VirtualDom_removeNode(changes, localPatches, xKey, xNextNode, index);
			index += xNextNode.b || 0;

			xIndex += 2;
			yIndex += 2;
			continue;
		}

		// insert y
		if (newMatch)
		{
			index++;
			_VirtualDom_insertNode(changes, localPatches, yKey, yNode, yIndex, inserts);
			_VirtualDom_diffHelp(xNode, yNextNode, localPatches, index);
			index += xNode.b || 0;

			xIndex += 1;
			yIndex += 2;
			continue;
		}

		// remove x
		if (oldMatch)
		{
			index++;
			_VirtualDom_removeNode(changes, localPatches, xKey, xNode, index);
			index += xNode.b || 0;

			index++;
			_VirtualDom_diffHelp(xNextNode, yNode, localPatches, index);
			index += xNextNode.b || 0;

			xIndex += 2;
			yIndex += 1;
			continue;
		}

		// remove x, insert y
		if (xNext && xNextKey === yNextKey)
		{
			index++;
			_VirtualDom_removeNode(changes, localPatches, xKey, xNode, index);
			_VirtualDom_insertNode(changes, localPatches, yKey, yNode, yIndex, inserts);
			index += xNode.b || 0;

			index++;
			_VirtualDom_diffHelp(xNextNode, yNextNode, localPatches, index);
			index += xNextNode.b || 0;

			xIndex += 2;
			yIndex += 2;
			continue;
		}

		break;
	}

	// eat up any remaining nodes with removeNode and insertNode

	while (xIndex < xLen)
	{
		index++;
		var x = xKids[xIndex];
		var xNode = x.b;
		_VirtualDom_removeNode(changes, localPatches, x.a, xNode, index);
		index += xNode.b || 0;
		xIndex++;
	}

	while (yIndex < yLen)
	{
		var endInserts = endInserts || [];
		var y = yKids[yIndex];
		_VirtualDom_insertNode(changes, localPatches, y.a, y.b, undefined, endInserts);
		yIndex++;
	}

	if (localPatches.length > 0 || inserts.length > 0 || endInserts)
	{
		_VirtualDom_pushPatch(patches, 8, rootIndex, {
			w: localPatches,
			x: inserts,
			y: endInserts
		});
	}
}



// CHANGES FROM KEYED DIFF


var _VirtualDom_POSTFIX = '_elmW6BL';


function _VirtualDom_insertNode(changes, localPatches, key, vnode, yIndex, inserts)
{
	var entry = changes[key];

	// never seen this key before
	if (!entry)
	{
		entry = {
			c: 0,
			z: vnode,
			r: yIndex,
			s: undefined
		};

		inserts.push({ r: yIndex, A: entry });
		changes[key] = entry;

		return;
	}

	// this key was removed earlier, a match!
	if (entry.c === 1)
	{
		inserts.push({ r: yIndex, A: entry });

		entry.c = 2;
		var subPatches = [];
		_VirtualDom_diffHelp(entry.z, vnode, subPatches, entry.r);
		entry.r = yIndex;
		entry.s.s = {
			w: subPatches,
			A: entry
		};

		return;
	}

	// this key has already been inserted or moved, a duplicate!
	_VirtualDom_insertNode(changes, localPatches, key + _VirtualDom_POSTFIX, vnode, yIndex, inserts);
}


function _VirtualDom_removeNode(changes, localPatches, key, vnode, index)
{
	var entry = changes[key];

	// never seen this key before
	if (!entry)
	{
		var patch = _VirtualDom_pushPatch(localPatches, 9, index, undefined);

		changes[key] = {
			c: 1,
			z: vnode,
			r: index,
			s: patch
		};

		return;
	}

	// this key was inserted earlier, a match!
	if (entry.c === 0)
	{
		entry.c = 2;
		var subPatches = [];
		_VirtualDom_diffHelp(vnode, entry.z, subPatches, index);

		_VirtualDom_pushPatch(localPatches, 9, index, {
			w: subPatches,
			A: entry
		});

		return;
	}

	// this key has already been removed or moved, a duplicate!
	_VirtualDom_removeNode(changes, localPatches, key + _VirtualDom_POSTFIX, vnode, index);
}



// ADD DOM NODES
//
// Each DOM node has an "index" assigned in order of traversal. It is important
// to minimize our crawl over the actual DOM, so these indexes (along with the
// descendantsCount of virtual nodes) let us skip touching entire subtrees of
// the DOM if we know there are no patches there.


function _VirtualDom_addDomNodes(domNode, vNode, patches, eventNode)
{
	_VirtualDom_addDomNodesHelp(domNode, vNode, patches, 0, 0, vNode.b, eventNode);
}


// assumes `patches` is non-empty and indexes increase monotonically.
function _VirtualDom_addDomNodesHelp(domNode, vNode, patches, i, low, high, eventNode)
{
	var patch = patches[i];
	var index = patch.r;

	while (index === low)
	{
		var patchType = patch.$;

		if (patchType === 1)
		{
			_VirtualDom_addDomNodes(domNode, vNode.k, patch.s, eventNode);
		}
		else if (patchType === 8)
		{
			patch.t = domNode;
			patch.u = eventNode;

			var subPatches = patch.s.w;
			if (subPatches.length > 0)
			{
				_VirtualDom_addDomNodesHelp(domNode, vNode, subPatches, 0, low, high, eventNode);
			}
		}
		else if (patchType === 9)
		{
			patch.t = domNode;
			patch.u = eventNode;

			var data = patch.s;
			if (data)
			{
				data.A.s = domNode;
				var subPatches = data.w;
				if (subPatches.length > 0)
				{
					_VirtualDom_addDomNodesHelp(domNode, vNode, subPatches, 0, low, high, eventNode);
				}
			}
		}
		else
		{
			patch.t = domNode;
			patch.u = eventNode;
		}

		i++;

		if (!(patch = patches[i]) || (index = patch.r) > high)
		{
			return i;
		}
	}

	var tag = vNode.$;

	if (tag === 4)
	{
		var subNode = vNode.k;

		while (subNode.$ === 4)
		{
			subNode = subNode.k;
		}

		return _VirtualDom_addDomNodesHelp(domNode, subNode, patches, i, low + 1, high, domNode.elm_event_node_ref);
	}

	// tag must be 1 or 2 at this point

	var vKids = vNode.e;
	var childNodes = domNode.childNodes;
	for (var j = 0; j < vKids.length; j++)
	{
		low++;
		var vKid = tag === 1 ? vKids[j] : vKids[j].b;
		var nextLow = low + (vKid.b || 0);
		if (low <= index && index <= nextLow)
		{
			i = _VirtualDom_addDomNodesHelp(childNodes[j], vKid, patches, i, low, nextLow, eventNode);
			if (!(patch = patches[i]) || (index = patch.r) > high)
			{
				return i;
			}
		}
		low = nextLow;
	}
	return i;
}



// APPLY PATCHES


function _VirtualDom_applyPatches(rootDomNode, oldVirtualNode, patches, eventNode)
{
	if (patches.length === 0)
	{
		return rootDomNode;
	}

	_VirtualDom_addDomNodes(rootDomNode, oldVirtualNode, patches, eventNode);
	return _VirtualDom_applyPatchesHelp(rootDomNode, patches);
}

function _VirtualDom_applyPatchesHelp(rootDomNode, patches)
{
	for (var i = 0; i < patches.length; i++)
	{
		var patch = patches[i];
		var localDomNode = patch.t
		var newNode = _VirtualDom_applyPatch(localDomNode, patch);
		if (localDomNode === rootDomNode)
		{
			rootDomNode = newNode;
		}
	}
	return rootDomNode;
}

function _VirtualDom_applyPatch(domNode, patch)
{
	switch (patch.$)
	{
		case 0:
			return _VirtualDom_applyPatchRedraw(domNode, patch.s, patch.u);

		case 4:
			_VirtualDom_applyFacts(domNode, patch.u, patch.s);
			return domNode;

		case 3:
			domNode.replaceData(0, domNode.length, patch.s);
			return domNode;

		case 1:
			return _VirtualDom_applyPatchesHelp(domNode, patch.s);

		case 2:
			if (domNode.elm_event_node_ref)
			{
				domNode.elm_event_node_ref.j = patch.s;
			}
			else
			{
				domNode.elm_event_node_ref = { j: patch.s, p: patch.u };
			}
			return domNode;

		case 6:
			var data = patch.s;
			for (var i = 0; i < data.i; i++)
			{
				domNode.removeChild(domNode.childNodes[data.v]);
			}
			return domNode;

		case 7:
			var data = patch.s;
			var kids = data.e;
			var i = data.v;
			var theEnd = domNode.childNodes[i];
			for (; i < kids.length; i++)
			{
				domNode.insertBefore(_VirtualDom_render(kids[i], patch.u), theEnd);
			}
			return domNode;

		case 9:
			var data = patch.s;
			if (!data)
			{
				domNode.parentNode.removeChild(domNode);
				return domNode;
			}
			var entry = data.A;
			if (typeof entry.r !== 'undefined')
			{
				domNode.parentNode.removeChild(domNode);
			}
			entry.s = _VirtualDom_applyPatchesHelp(domNode, data.w);
			return domNode;

		case 8:
			return _VirtualDom_applyPatchReorder(domNode, patch);

		case 5:
			return patch.s(domNode);

		default:
			_Debug_crash(10); // 'Ran into an unknown patch!'
	}
}


function _VirtualDom_applyPatchRedraw(domNode, vNode, eventNode)
{
	var parentNode = domNode.parentNode;
	var newNode = _VirtualDom_render(vNode, eventNode);

	if (!newNode.elm_event_node_ref)
	{
		newNode.elm_event_node_ref = domNode.elm_event_node_ref;
	}

	if (parentNode && newNode !== domNode)
	{
		parentNode.replaceChild(newNode, domNode);
	}
	return newNode;
}


function _VirtualDom_applyPatchReorder(domNode, patch)
{
	var data = patch.s;

	// remove end inserts
	var frag = _VirtualDom_applyPatchReorderEndInsertsHelp(data.y, patch);

	// removals
	domNode = _VirtualDom_applyPatchesHelp(domNode, data.w);

	// inserts
	var inserts = data.x;
	for (var i = 0; i < inserts.length; i++)
	{
		var insert = inserts[i];
		var entry = insert.A;
		var node = entry.c === 2
			? entry.s
			: _VirtualDom_render(entry.z, patch.u);
		domNode.insertBefore(node, domNode.childNodes[insert.r]);
	}

	// add end inserts
	if (frag)
	{
		_VirtualDom_appendChild(domNode, frag);
	}

	return domNode;
}


function _VirtualDom_applyPatchReorderEndInsertsHelp(endInserts, patch)
{
	if (!endInserts)
	{
		return;
	}

	var frag = _VirtualDom_doc.createDocumentFragment();
	for (var i = 0; i < endInserts.length; i++)
	{
		var insert = endInserts[i];
		var entry = insert.A;
		_VirtualDom_appendChild(frag, entry.c === 2
			? entry.s
			: _VirtualDom_render(entry.z, patch.u)
		);
	}
	return frag;
}


function _VirtualDom_virtualize(node)
{
	// TEXT NODES

	if (node.nodeType === 3)
	{
		return _VirtualDom_text(node.textContent);
	}


	// WEIRD NODES

	if (node.nodeType !== 1)
	{
		return _VirtualDom_text('');
	}


	// ELEMENT NODES

	var attrList = _List_Nil;
	var attrs = node.attributes;
	for (var i = attrs.length; i--; )
	{
		var attr = attrs[i];
		var name = attr.name;
		var value = attr.value;
		attrList = _List_Cons( A2(_VirtualDom_attribute, name, value), attrList );
	}

	var tag = node.tagName.toLowerCase();
	var kidList = _List_Nil;
	var kids = node.childNodes;

	for (var i = kids.length; i--; )
	{
		kidList = _List_Cons(_VirtualDom_virtualize(kids[i]), kidList);
	}
	return A3(_VirtualDom_node, tag, attrList, kidList);
}

function _VirtualDom_dekey(keyedNode)
{
	var keyedKids = keyedNode.e;
	var len = keyedKids.length;
	var kids = new Array(len);
	for (var i = 0; i < len; i++)
	{
		kids[i] = keyedKids[i].b;
	}

	return {
		$: 1,
		c: keyedNode.c,
		d: keyedNode.d,
		e: kids,
		f: keyedNode.f,
		b: keyedNode.b
	};
}




// ELEMENT


var _Debugger_element;

var _Browser_element = _Debugger_element || F4(function(impl, flagDecoder, debugMetadata, args)
{
	return _Platform_initialize(
		flagDecoder,
		args,
		impl.aK,
		impl.aS,
		impl.aQ,
		function(sendToApp, initialModel) {
			var view = impl.aT;
			/**/
			var domNode = args['node'];
			//*/
			/**_UNUSED/
			var domNode = args && args['node'] ? args['node'] : _Debug_crash(0);
			//*/
			var currNode = _VirtualDom_virtualize(domNode);

			return _Browser_makeAnimator(initialModel, function(model)
			{
				var nextNode = view(model);
				var patches = _VirtualDom_diff(currNode, nextNode);
				domNode = _VirtualDom_applyPatches(domNode, currNode, patches, sendToApp);
				currNode = nextNode;
			});
		}
	);
});



// DOCUMENT


var _Debugger_document;

var _Browser_document = _Debugger_document || F4(function(impl, flagDecoder, debugMetadata, args)
{
	return _Platform_initialize(
		flagDecoder,
		args,
		impl.aK,
		impl.aS,
		impl.aQ,
		function(sendToApp, initialModel) {
			var divertHrefToApp = impl.V && impl.V(sendToApp)
			var view = impl.aT;
			var title = _VirtualDom_doc.title;
			var bodyNode = _VirtualDom_doc.body;
			var currNode = _VirtualDom_virtualize(bodyNode);
			return _Browser_makeAnimator(initialModel, function(model)
			{
				_VirtualDom_divertHrefToApp = divertHrefToApp;
				var doc = view(model);
				var nextNode = _VirtualDom_node('body')(_List_Nil)(doc.aD);
				var patches = _VirtualDom_diff(currNode, nextNode);
				bodyNode = _VirtualDom_applyPatches(bodyNode, currNode, patches, sendToApp);
				currNode = nextNode;
				_VirtualDom_divertHrefToApp = 0;
				(title !== doc.aR) && (_VirtualDom_doc.title = title = doc.aR);
			});
		}
	);
});



// ANIMATION


var _Browser_cancelAnimationFrame =
	typeof cancelAnimationFrame !== 'undefined'
		? cancelAnimationFrame
		: function(id) { clearTimeout(id); };

var _Browser_requestAnimationFrame =
	typeof requestAnimationFrame !== 'undefined'
		? requestAnimationFrame
		: function(callback) { return setTimeout(callback, 1000 / 60); };


function _Browser_makeAnimator(model, draw)
{
	draw(model);

	var state = 0;

	function updateIfNeeded()
	{
		state = state === 1
			? 0
			: ( _Browser_requestAnimationFrame(updateIfNeeded), draw(model), 1 );
	}

	return function(nextModel, isSync)
	{
		model = nextModel;

		isSync
			? ( draw(model),
				state === 2 && (state = 1)
				)
			: ( state === 0 && _Browser_requestAnimationFrame(updateIfNeeded),
				state = 2
				);
	};
}



// APPLICATION


function _Browser_application(impl)
{
	var onUrlChange = impl.aM;
	var onUrlRequest = impl.aN;
	var key = function() { key.a(onUrlChange(_Browser_getUrl())); };

	return _Browser_document({
		V: function(sendToApp)
		{
			key.a = sendToApp;
			_Browser_window.addEventListener('popstate', key);
			_Browser_window.navigator.userAgent.indexOf('Trident') < 0 || _Browser_window.addEventListener('hashchange', key);

			return F2(function(domNode, event)
			{
				if (!event.ctrlKey && !event.metaKey && !event.shiftKey && event.button < 1 && !domNode.target && !domNode.hasAttribute('download'))
				{
					event.preventDefault();
					var href = domNode.href;
					var curr = _Browser_getUrl();
					var next = $elm$url$Url$fromString(href).a;
					sendToApp(onUrlRequest(
						(next
							&& curr.aq === next.aq
							&& curr.ah === next.ah
							&& curr.an.a === next.an.a
						)
							? $elm$browser$Browser$Internal(next)
							: $elm$browser$Browser$External(href)
					));
				}
			});
		},
		aK: function(flags)
		{
			return A3(impl.aK, flags, _Browser_getUrl(), key);
		},
		aT: impl.aT,
		aS: impl.aS,
		aQ: impl.aQ
	});
}

function _Browser_getUrl()
{
	return $elm$url$Url$fromString(_VirtualDom_doc.location.href).a || _Debug_crash(1);
}

var _Browser_go = F2(function(key, n)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function() {
		n && history.go(n);
		key();
	}));
});

var _Browser_pushUrl = F2(function(key, url)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function() {
		history.pushState({}, '', url);
		key();
	}));
});

var _Browser_replaceUrl = F2(function(key, url)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function() {
		history.replaceState({}, '', url);
		key();
	}));
});



// GLOBAL EVENTS


var _Browser_fakeNode = { addEventListener: function() {}, removeEventListener: function() {} };
var _Browser_doc = typeof document !== 'undefined' ? document : _Browser_fakeNode;
var _Browser_window = typeof window !== 'undefined' ? window : _Browser_fakeNode;

var _Browser_on = F3(function(node, eventName, sendToSelf)
{
	return _Scheduler_spawn(_Scheduler_binding(function(callback)
	{
		function handler(event)	{ _Scheduler_rawSpawn(sendToSelf(event)); }
		node.addEventListener(eventName, handler, _VirtualDom_passiveSupported && { passive: true });
		return function() { node.removeEventListener(eventName, handler); };
	}));
});

var _Browser_decodeEvent = F2(function(decoder, event)
{
	var result = _Json_runHelp(decoder, event);
	return $elm$core$Result$isOk(result) ? $elm$core$Maybe$Just(result.a) : $elm$core$Maybe$Nothing;
});



// PAGE VISIBILITY


function _Browser_visibilityInfo()
{
	return (typeof _VirtualDom_doc.hidden !== 'undefined')
		? { aI: 'hidden', aE: 'visibilitychange' }
		:
	(typeof _VirtualDom_doc.mozHidden !== 'undefined')
		? { aI: 'mozHidden', aE: 'mozvisibilitychange' }
		:
	(typeof _VirtualDom_doc.msHidden !== 'undefined')
		? { aI: 'msHidden', aE: 'msvisibilitychange' }
		:
	(typeof _VirtualDom_doc.webkitHidden !== 'undefined')
		? { aI: 'webkitHidden', aE: 'webkitvisibilitychange' }
		: { aI: 'hidden', aE: 'visibilitychange' };
}



// ANIMATION FRAMES


function _Browser_rAF()
{
	return _Scheduler_binding(function(callback)
	{
		var id = _Browser_requestAnimationFrame(function() {
			callback(_Scheduler_succeed(Date.now()));
		});

		return function() {
			_Browser_cancelAnimationFrame(id);
		};
	});
}


function _Browser_now()
{
	return _Scheduler_binding(function(callback)
	{
		callback(_Scheduler_succeed(Date.now()));
	});
}



// DOM STUFF


function _Browser_withNode(id, doStuff)
{
	return _Scheduler_binding(function(callback)
	{
		_Browser_requestAnimationFrame(function() {
			var node = document.getElementById(id);
			callback(node
				? _Scheduler_succeed(doStuff(node))
				: _Scheduler_fail($elm$browser$Browser$Dom$NotFound(id))
			);
		});
	});
}


function _Browser_withWindow(doStuff)
{
	return _Scheduler_binding(function(callback)
	{
		_Browser_requestAnimationFrame(function() {
			callback(_Scheduler_succeed(doStuff()));
		});
	});
}


// FOCUS and BLUR


var _Browser_call = F2(function(functionName, id)
{
	return _Browser_withNode(id, function(node) {
		node[functionName]();
		return _Utils_Tuple0;
	});
});



// WINDOW VIEWPORT


function _Browser_getViewport()
{
	return {
		au: _Browser_getScene(),
		ax: {
			az: _Browser_window.pageXOffset,
			aA: _Browser_window.pageYOffset,
			ay: _Browser_doc.documentElement.clientWidth,
			ag: _Browser_doc.documentElement.clientHeight
		}
	};
}

function _Browser_getScene()
{
	var body = _Browser_doc.body;
	var elem = _Browser_doc.documentElement;
	return {
		ay: Math.max(body.scrollWidth, body.offsetWidth, elem.scrollWidth, elem.offsetWidth, elem.clientWidth),
		ag: Math.max(body.scrollHeight, body.offsetHeight, elem.scrollHeight, elem.offsetHeight, elem.clientHeight)
	};
}

var _Browser_setViewport = F2(function(x, y)
{
	return _Browser_withWindow(function()
	{
		_Browser_window.scroll(x, y);
		return _Utils_Tuple0;
	});
});



// ELEMENT VIEWPORT


function _Browser_getViewportOf(id)
{
	return _Browser_withNode(id, function(node)
	{
		return {
			au: {
				ay: node.scrollWidth,
				ag: node.scrollHeight
			},
			ax: {
				az: node.scrollLeft,
				aA: node.scrollTop,
				ay: node.clientWidth,
				ag: node.clientHeight
			}
		};
	});
}


var _Browser_setViewportOf = F3(function(id, x, y)
{
	return _Browser_withNode(id, function(node)
	{
		node.scrollLeft = x;
		node.scrollTop = y;
		return _Utils_Tuple0;
	});
});



// ELEMENT


function _Browser_getElement(id)
{
	return _Browser_withNode(id, function(node)
	{
		var rect = node.getBoundingClientRect();
		var x = _Browser_window.pageXOffset;
		var y = _Browser_window.pageYOffset;
		return {
			au: _Browser_getScene(),
			ax: {
				az: x,
				aA: y,
				ay: _Browser_doc.documentElement.clientWidth,
				ag: _Browser_doc.documentElement.clientHeight
			},
			aG: {
				az: x + rect.left,
				aA: y + rect.top,
				ay: rect.width,
				ag: rect.height
			}
		};
	});
}



// LOAD and RELOAD


function _Browser_reload(skipCache)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function(callback)
	{
		_VirtualDom_doc.location.reload(skipCache);
	}));
}

function _Browser_load(url)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function(callback)
	{
		try
		{
			_Browser_window.location = url;
		}
		catch(err)
		{
			// Only Firefox can throw a NS_ERROR_MALFORMED_URI exception here.
			// Other browsers reload the page, so let's be consistent about that.
			_VirtualDom_doc.location.reload(false);
		}
	}));
}



function _Time_now(millisToPosix)
{
	return _Scheduler_binding(function(callback)
	{
		callback(_Scheduler_succeed(millisToPosix(Date.now())));
	});
}

var _Time_setInterval = F2(function(interval, task)
{
	return _Scheduler_binding(function(callback)
	{
		var id = setInterval(function() { _Scheduler_rawSpawn(task); }, interval);
		return function() { clearInterval(id); };
	});
});

function _Time_here()
{
	return _Scheduler_binding(function(callback)
	{
		callback(_Scheduler_succeed(
			A2($elm$time$Time$customZone, -(new Date().getTimezoneOffset()), _List_Nil)
		));
	});
}


function _Time_getZoneName()
{
	return _Scheduler_binding(function(callback)
	{
		try
		{
			var name = $elm$time$Time$Name(Intl.DateTimeFormat().resolvedOptions().timeZone);
		}
		catch (e)
		{
			var name = $elm$time$Time$Offset(new Date().getTimezoneOffset());
		}
		callback(_Scheduler_succeed(name));
	});
}



var _Bitwise_and = F2(function(a, b)
{
	return a & b;
});

var _Bitwise_or = F2(function(a, b)
{
	return a | b;
});

var _Bitwise_xor = F2(function(a, b)
{
	return a ^ b;
});

function _Bitwise_complement(a)
{
	return ~a;
};

var _Bitwise_shiftLeftBy = F2(function(offset, a)
{
	return a << offset;
});

var _Bitwise_shiftRightBy = F2(function(offset, a)
{
	return a >> offset;
});

var _Bitwise_shiftRightZfBy = F2(function(offset, a)
{
	return a >>> offset;
});
var $elm$core$Basics$EQ = 1;
var $elm$core$Basics$GT = 2;
var $elm$core$Basics$LT = 0;
var $elm$core$List$cons = _List_cons;
var $elm$core$Dict$foldr = F3(
	function (func, acc, t) {
		foldr:
		while (true) {
			if (t.$ === -2) {
				return acc;
			} else {
				var key = t.b;
				var value = t.c;
				var left = t.d;
				var right = t.e;
				var $temp$func = func,
					$temp$acc = A3(
					func,
					key,
					value,
					A3($elm$core$Dict$foldr, func, acc, right)),
					$temp$t = left;
				func = $temp$func;
				acc = $temp$acc;
				t = $temp$t;
				continue foldr;
			}
		}
	});
var $elm$core$Dict$toList = function (dict) {
	return A3(
		$elm$core$Dict$foldr,
		F3(
			function (key, value, list) {
				return A2(
					$elm$core$List$cons,
					_Utils_Tuple2(key, value),
					list);
			}),
		_List_Nil,
		dict);
};
var $elm$core$Dict$keys = function (dict) {
	return A3(
		$elm$core$Dict$foldr,
		F3(
			function (key, value, keyList) {
				return A2($elm$core$List$cons, key, keyList);
			}),
		_List_Nil,
		dict);
};
var $elm$core$Set$toList = function (_v0) {
	var dict = _v0;
	return $elm$core$Dict$keys(dict);
};
var $elm$core$Elm$JsArray$foldr = _JsArray_foldr;
var $elm$core$Array$foldr = F3(
	function (func, baseCase, _v0) {
		var tree = _v0.c;
		var tail = _v0.d;
		var helper = F2(
			function (node, acc) {
				if (!node.$) {
					var subTree = node.a;
					return A3($elm$core$Elm$JsArray$foldr, helper, acc, subTree);
				} else {
					var values = node.a;
					return A3($elm$core$Elm$JsArray$foldr, func, acc, values);
				}
			});
		return A3(
			$elm$core$Elm$JsArray$foldr,
			helper,
			A3($elm$core$Elm$JsArray$foldr, func, baseCase, tail),
			tree);
	});
var $elm$core$Array$toList = function (array) {
	return A3($elm$core$Array$foldr, $elm$core$List$cons, _List_Nil, array);
};
var $elm$core$Result$Err = function (a) {
	return {$: 1, a: a};
};
var $elm$json$Json$Decode$Failure = F2(
	function (a, b) {
		return {$: 3, a: a, b: b};
	});
var $elm$json$Json$Decode$Field = F2(
	function (a, b) {
		return {$: 0, a: a, b: b};
	});
var $elm$json$Json$Decode$Index = F2(
	function (a, b) {
		return {$: 1, a: a, b: b};
	});
var $elm$core$Result$Ok = function (a) {
	return {$: 0, a: a};
};
var $elm$json$Json$Decode$OneOf = function (a) {
	return {$: 2, a: a};
};
var $elm$core$Basics$False = 1;
var $elm$core$Basics$add = _Basics_add;
var $elm$core$Maybe$Just = function (a) {
	return {$: 0, a: a};
};
var $elm$core$Maybe$Nothing = {$: 1};
var $elm$core$String$all = _String_all;
var $elm$core$Basics$and = _Basics_and;
var $elm$core$Basics$append = _Utils_append;
var $elm$json$Json$Encode$encode = _Json_encode;
var $elm$core$String$fromInt = _String_fromNumber;
var $elm$core$String$join = F2(
	function (sep, chunks) {
		return A2(
			_String_join,
			sep,
			_List_toArray(chunks));
	});
var $elm$core$String$split = F2(
	function (sep, string) {
		return _List_fromArray(
			A2(_String_split, sep, string));
	});
var $elm$json$Json$Decode$indent = function (str) {
	return A2(
		$elm$core$String$join,
		'\n    ',
		A2($elm$core$String$split, '\n', str));
};
var $elm$core$List$foldl = F3(
	function (func, acc, list) {
		foldl:
		while (true) {
			if (!list.b) {
				return acc;
			} else {
				var x = list.a;
				var xs = list.b;
				var $temp$func = func,
					$temp$acc = A2(func, x, acc),
					$temp$list = xs;
				func = $temp$func;
				acc = $temp$acc;
				list = $temp$list;
				continue foldl;
			}
		}
	});
var $elm$core$List$length = function (xs) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (_v0, i) {
				return i + 1;
			}),
		0,
		xs);
};
var $elm$core$List$map2 = _List_map2;
var $elm$core$Basics$le = _Utils_le;
var $elm$core$Basics$sub = _Basics_sub;
var $elm$core$List$rangeHelp = F3(
	function (lo, hi, list) {
		rangeHelp:
		while (true) {
			if (_Utils_cmp(lo, hi) < 1) {
				var $temp$lo = lo,
					$temp$hi = hi - 1,
					$temp$list = A2($elm$core$List$cons, hi, list);
				lo = $temp$lo;
				hi = $temp$hi;
				list = $temp$list;
				continue rangeHelp;
			} else {
				return list;
			}
		}
	});
var $elm$core$List$range = F2(
	function (lo, hi) {
		return A3($elm$core$List$rangeHelp, lo, hi, _List_Nil);
	});
var $elm$core$List$indexedMap = F2(
	function (f, xs) {
		return A3(
			$elm$core$List$map2,
			f,
			A2(
				$elm$core$List$range,
				0,
				$elm$core$List$length(xs) - 1),
			xs);
	});
var $elm$core$Char$toCode = _Char_toCode;
var $elm$core$Char$isLower = function (_char) {
	var code = $elm$core$Char$toCode(_char);
	return (97 <= code) && (code <= 122);
};
var $elm$core$Char$isUpper = function (_char) {
	var code = $elm$core$Char$toCode(_char);
	return (code <= 90) && (65 <= code);
};
var $elm$core$Basics$or = _Basics_or;
var $elm$core$Char$isAlpha = function (_char) {
	return $elm$core$Char$isLower(_char) || $elm$core$Char$isUpper(_char);
};
var $elm$core$Char$isDigit = function (_char) {
	var code = $elm$core$Char$toCode(_char);
	return (code <= 57) && (48 <= code);
};
var $elm$core$Char$isAlphaNum = function (_char) {
	return $elm$core$Char$isLower(_char) || ($elm$core$Char$isUpper(_char) || $elm$core$Char$isDigit(_char));
};
var $elm$core$List$reverse = function (list) {
	return A3($elm$core$List$foldl, $elm$core$List$cons, _List_Nil, list);
};
var $elm$core$String$uncons = _String_uncons;
var $elm$json$Json$Decode$errorOneOf = F2(
	function (i, error) {
		return '\n\n(' + ($elm$core$String$fromInt(i + 1) + (') ' + $elm$json$Json$Decode$indent(
			$elm$json$Json$Decode$errorToString(error))));
	});
var $elm$json$Json$Decode$errorToString = function (error) {
	return A2($elm$json$Json$Decode$errorToStringHelp, error, _List_Nil);
};
var $elm$json$Json$Decode$errorToStringHelp = F2(
	function (error, context) {
		errorToStringHelp:
		while (true) {
			switch (error.$) {
				case 0:
					var f = error.a;
					var err = error.b;
					var isSimple = function () {
						var _v1 = $elm$core$String$uncons(f);
						if (_v1.$ === 1) {
							return false;
						} else {
							var _v2 = _v1.a;
							var _char = _v2.a;
							var rest = _v2.b;
							return $elm$core$Char$isAlpha(_char) && A2($elm$core$String$all, $elm$core$Char$isAlphaNum, rest);
						}
					}();
					var fieldName = isSimple ? ('.' + f) : ('[\'' + (f + '\']'));
					var $temp$error = err,
						$temp$context = A2($elm$core$List$cons, fieldName, context);
					error = $temp$error;
					context = $temp$context;
					continue errorToStringHelp;
				case 1:
					var i = error.a;
					var err = error.b;
					var indexName = '[' + ($elm$core$String$fromInt(i) + ']');
					var $temp$error = err,
						$temp$context = A2($elm$core$List$cons, indexName, context);
					error = $temp$error;
					context = $temp$context;
					continue errorToStringHelp;
				case 2:
					var errors = error.a;
					if (!errors.b) {
						return 'Ran into a Json.Decode.oneOf with no possibilities' + function () {
							if (!context.b) {
								return '!';
							} else {
								return ' at json' + A2(
									$elm$core$String$join,
									'',
									$elm$core$List$reverse(context));
							}
						}();
					} else {
						if (!errors.b.b) {
							var err = errors.a;
							var $temp$error = err,
								$temp$context = context;
							error = $temp$error;
							context = $temp$context;
							continue errorToStringHelp;
						} else {
							var starter = function () {
								if (!context.b) {
									return 'Json.Decode.oneOf';
								} else {
									return 'The Json.Decode.oneOf at json' + A2(
										$elm$core$String$join,
										'',
										$elm$core$List$reverse(context));
								}
							}();
							var introduction = starter + (' failed in the following ' + ($elm$core$String$fromInt(
								$elm$core$List$length(errors)) + ' ways:'));
							return A2(
								$elm$core$String$join,
								'\n\n',
								A2(
									$elm$core$List$cons,
									introduction,
									A2($elm$core$List$indexedMap, $elm$json$Json$Decode$errorOneOf, errors)));
						}
					}
				default:
					var msg = error.a;
					var json = error.b;
					var introduction = function () {
						if (!context.b) {
							return 'Problem with the given value:\n\n';
						} else {
							return 'Problem with the value at json' + (A2(
								$elm$core$String$join,
								'',
								$elm$core$List$reverse(context)) + ':\n\n    ');
						}
					}();
					return introduction + ($elm$json$Json$Decode$indent(
						A2($elm$json$Json$Encode$encode, 4, json)) + ('\n\n' + msg));
			}
		}
	});
var $elm$core$Array$branchFactor = 32;
var $elm$core$Array$Array_elm_builtin = F4(
	function (a, b, c, d) {
		return {$: 0, a: a, b: b, c: c, d: d};
	});
var $elm$core$Elm$JsArray$empty = _JsArray_empty;
var $elm$core$Basics$ceiling = _Basics_ceiling;
var $elm$core$Basics$fdiv = _Basics_fdiv;
var $elm$core$Basics$logBase = F2(
	function (base, number) {
		return _Basics_log(number) / _Basics_log(base);
	});
var $elm$core$Basics$toFloat = _Basics_toFloat;
var $elm$core$Array$shiftStep = $elm$core$Basics$ceiling(
	A2($elm$core$Basics$logBase, 2, $elm$core$Array$branchFactor));
var $elm$core$Array$empty = A4($elm$core$Array$Array_elm_builtin, 0, $elm$core$Array$shiftStep, $elm$core$Elm$JsArray$empty, $elm$core$Elm$JsArray$empty);
var $elm$core$Elm$JsArray$initialize = _JsArray_initialize;
var $elm$core$Array$Leaf = function (a) {
	return {$: 1, a: a};
};
var $elm$core$Basics$apL = F2(
	function (f, x) {
		return f(x);
	});
var $elm$core$Basics$apR = F2(
	function (x, f) {
		return f(x);
	});
var $elm$core$Basics$eq = _Utils_equal;
var $elm$core$Basics$floor = _Basics_floor;
var $elm$core$Elm$JsArray$length = _JsArray_length;
var $elm$core$Basics$gt = _Utils_gt;
var $elm$core$Basics$max = F2(
	function (x, y) {
		return (_Utils_cmp(x, y) > 0) ? x : y;
	});
var $elm$core$Basics$mul = _Basics_mul;
var $elm$core$Array$SubTree = function (a) {
	return {$: 0, a: a};
};
var $elm$core$Elm$JsArray$initializeFromList = _JsArray_initializeFromList;
var $elm$core$Array$compressNodes = F2(
	function (nodes, acc) {
		compressNodes:
		while (true) {
			var _v0 = A2($elm$core$Elm$JsArray$initializeFromList, $elm$core$Array$branchFactor, nodes);
			var node = _v0.a;
			var remainingNodes = _v0.b;
			var newAcc = A2(
				$elm$core$List$cons,
				$elm$core$Array$SubTree(node),
				acc);
			if (!remainingNodes.b) {
				return $elm$core$List$reverse(newAcc);
			} else {
				var $temp$nodes = remainingNodes,
					$temp$acc = newAcc;
				nodes = $temp$nodes;
				acc = $temp$acc;
				continue compressNodes;
			}
		}
	});
var $elm$core$Tuple$first = function (_v0) {
	var x = _v0.a;
	return x;
};
var $elm$core$Array$treeFromBuilder = F2(
	function (nodeList, nodeListSize) {
		treeFromBuilder:
		while (true) {
			var newNodeSize = $elm$core$Basics$ceiling(nodeListSize / $elm$core$Array$branchFactor);
			if (newNodeSize === 1) {
				return A2($elm$core$Elm$JsArray$initializeFromList, $elm$core$Array$branchFactor, nodeList).a;
			} else {
				var $temp$nodeList = A2($elm$core$Array$compressNodes, nodeList, _List_Nil),
					$temp$nodeListSize = newNodeSize;
				nodeList = $temp$nodeList;
				nodeListSize = $temp$nodeListSize;
				continue treeFromBuilder;
			}
		}
	});
var $elm$core$Array$builderToArray = F2(
	function (reverseNodeList, builder) {
		if (!builder.a) {
			return A4(
				$elm$core$Array$Array_elm_builtin,
				$elm$core$Elm$JsArray$length(builder.c),
				$elm$core$Array$shiftStep,
				$elm$core$Elm$JsArray$empty,
				builder.c);
		} else {
			var treeLen = builder.a * $elm$core$Array$branchFactor;
			var depth = $elm$core$Basics$floor(
				A2($elm$core$Basics$logBase, $elm$core$Array$branchFactor, treeLen - 1));
			var correctNodeList = reverseNodeList ? $elm$core$List$reverse(builder.d) : builder.d;
			var tree = A2($elm$core$Array$treeFromBuilder, correctNodeList, builder.a);
			return A4(
				$elm$core$Array$Array_elm_builtin,
				$elm$core$Elm$JsArray$length(builder.c) + treeLen,
				A2($elm$core$Basics$max, 5, depth * $elm$core$Array$shiftStep),
				tree,
				builder.c);
		}
	});
var $elm$core$Basics$idiv = _Basics_idiv;
var $elm$core$Basics$lt = _Utils_lt;
var $elm$core$Array$initializeHelp = F5(
	function (fn, fromIndex, len, nodeList, tail) {
		initializeHelp:
		while (true) {
			if (fromIndex < 0) {
				return A2(
					$elm$core$Array$builderToArray,
					false,
					{d: nodeList, a: (len / $elm$core$Array$branchFactor) | 0, c: tail});
			} else {
				var leaf = $elm$core$Array$Leaf(
					A3($elm$core$Elm$JsArray$initialize, $elm$core$Array$branchFactor, fromIndex, fn));
				var $temp$fn = fn,
					$temp$fromIndex = fromIndex - $elm$core$Array$branchFactor,
					$temp$len = len,
					$temp$nodeList = A2($elm$core$List$cons, leaf, nodeList),
					$temp$tail = tail;
				fn = $temp$fn;
				fromIndex = $temp$fromIndex;
				len = $temp$len;
				nodeList = $temp$nodeList;
				tail = $temp$tail;
				continue initializeHelp;
			}
		}
	});
var $elm$core$Basics$remainderBy = _Basics_remainderBy;
var $elm$core$Array$initialize = F2(
	function (len, fn) {
		if (len <= 0) {
			return $elm$core$Array$empty;
		} else {
			var tailLen = len % $elm$core$Array$branchFactor;
			var tail = A3($elm$core$Elm$JsArray$initialize, tailLen, len - tailLen, fn);
			var initialFromIndex = (len - tailLen) - $elm$core$Array$branchFactor;
			return A5($elm$core$Array$initializeHelp, fn, initialFromIndex, len, _List_Nil, tail);
		}
	});
var $elm$core$Basics$True = 0;
var $elm$core$Result$isOk = function (result) {
	if (!result.$) {
		return true;
	} else {
		return false;
	}
};
var $elm$json$Json$Decode$map = _Json_map1;
var $elm$json$Json$Decode$map2 = _Json_map2;
var $elm$json$Json$Decode$succeed = _Json_succeed;
var $elm$virtual_dom$VirtualDom$toHandlerInt = function (handler) {
	switch (handler.$) {
		case 0:
			return 0;
		case 1:
			return 1;
		case 2:
			return 2;
		default:
			return 3;
	}
};
var $elm$browser$Browser$External = function (a) {
	return {$: 1, a: a};
};
var $elm$browser$Browser$Internal = function (a) {
	return {$: 0, a: a};
};
var $elm$core$Basics$identity = function (x) {
	return x;
};
var $elm$browser$Browser$Dom$NotFound = $elm$core$Basics$identity;
var $elm$url$Url$Http = 0;
var $elm$url$Url$Https = 1;
var $elm$url$Url$Url = F6(
	function (protocol, host, port_, path, query, fragment) {
		return {af: fragment, ah: host, al: path, an: port_, aq: protocol, ar: query};
	});
var $elm$core$String$contains = _String_contains;
var $elm$core$String$length = _String_length;
var $elm$core$String$slice = _String_slice;
var $elm$core$String$dropLeft = F2(
	function (n, string) {
		return (n < 1) ? string : A3(
			$elm$core$String$slice,
			n,
			$elm$core$String$length(string),
			string);
	});
var $elm$core$String$indexes = _String_indexes;
var $elm$core$String$isEmpty = function (string) {
	return string === '';
};
var $elm$core$String$left = F2(
	function (n, string) {
		return (n < 1) ? '' : A3($elm$core$String$slice, 0, n, string);
	});
var $elm$core$String$toInt = _String_toInt;
var $elm$url$Url$chompBeforePath = F5(
	function (protocol, path, params, frag, str) {
		if ($elm$core$String$isEmpty(str) || A2($elm$core$String$contains, '@', str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, ':', str);
			if (!_v0.b) {
				return $elm$core$Maybe$Just(
					A6($elm$url$Url$Url, protocol, str, $elm$core$Maybe$Nothing, path, params, frag));
			} else {
				if (!_v0.b.b) {
					var i = _v0.a;
					var _v1 = $elm$core$String$toInt(
						A2($elm$core$String$dropLeft, i + 1, str));
					if (_v1.$ === 1) {
						return $elm$core$Maybe$Nothing;
					} else {
						var port_ = _v1;
						return $elm$core$Maybe$Just(
							A6(
								$elm$url$Url$Url,
								protocol,
								A2($elm$core$String$left, i, str),
								port_,
								path,
								params,
								frag));
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			}
		}
	});
var $elm$url$Url$chompBeforeQuery = F4(
	function (protocol, params, frag, str) {
		if ($elm$core$String$isEmpty(str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, '/', str);
			if (!_v0.b) {
				return A5($elm$url$Url$chompBeforePath, protocol, '/', params, frag, str);
			} else {
				var i = _v0.a;
				return A5(
					$elm$url$Url$chompBeforePath,
					protocol,
					A2($elm$core$String$dropLeft, i, str),
					params,
					frag,
					A2($elm$core$String$left, i, str));
			}
		}
	});
var $elm$url$Url$chompBeforeFragment = F3(
	function (protocol, frag, str) {
		if ($elm$core$String$isEmpty(str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, '?', str);
			if (!_v0.b) {
				return A4($elm$url$Url$chompBeforeQuery, protocol, $elm$core$Maybe$Nothing, frag, str);
			} else {
				var i = _v0.a;
				return A4(
					$elm$url$Url$chompBeforeQuery,
					protocol,
					$elm$core$Maybe$Just(
						A2($elm$core$String$dropLeft, i + 1, str)),
					frag,
					A2($elm$core$String$left, i, str));
			}
		}
	});
var $elm$url$Url$chompAfterProtocol = F2(
	function (protocol, str) {
		if ($elm$core$String$isEmpty(str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, '#', str);
			if (!_v0.b) {
				return A3($elm$url$Url$chompBeforeFragment, protocol, $elm$core$Maybe$Nothing, str);
			} else {
				var i = _v0.a;
				return A3(
					$elm$url$Url$chompBeforeFragment,
					protocol,
					$elm$core$Maybe$Just(
						A2($elm$core$String$dropLeft, i + 1, str)),
					A2($elm$core$String$left, i, str));
			}
		}
	});
var $elm$core$String$startsWith = _String_startsWith;
var $elm$url$Url$fromString = function (str) {
	return A2($elm$core$String$startsWith, 'http://', str) ? A2(
		$elm$url$Url$chompAfterProtocol,
		0,
		A2($elm$core$String$dropLeft, 7, str)) : (A2($elm$core$String$startsWith, 'https://', str) ? A2(
		$elm$url$Url$chompAfterProtocol,
		1,
		A2($elm$core$String$dropLeft, 8, str)) : $elm$core$Maybe$Nothing);
};
var $elm$core$Basics$never = function (_v0) {
	never:
	while (true) {
		var nvr = _v0;
		var $temp$_v0 = nvr;
		_v0 = $temp$_v0;
		continue never;
	}
};
var $elm$core$Task$Perform = $elm$core$Basics$identity;
var $elm$core$Task$succeed = _Scheduler_succeed;
var $elm$core$Task$init = $elm$core$Task$succeed(0);
var $elm$core$List$foldrHelper = F4(
	function (fn, acc, ctr, ls) {
		if (!ls.b) {
			return acc;
		} else {
			var a = ls.a;
			var r1 = ls.b;
			if (!r1.b) {
				return A2(fn, a, acc);
			} else {
				var b = r1.a;
				var r2 = r1.b;
				if (!r2.b) {
					return A2(
						fn,
						a,
						A2(fn, b, acc));
				} else {
					var c = r2.a;
					var r3 = r2.b;
					if (!r3.b) {
						return A2(
							fn,
							a,
							A2(
								fn,
								b,
								A2(fn, c, acc)));
					} else {
						var d = r3.a;
						var r4 = r3.b;
						var res = (ctr > 500) ? A3(
							$elm$core$List$foldl,
							fn,
							acc,
							$elm$core$List$reverse(r4)) : A4($elm$core$List$foldrHelper, fn, acc, ctr + 1, r4);
						return A2(
							fn,
							a,
							A2(
								fn,
								b,
								A2(
									fn,
									c,
									A2(fn, d, res))));
					}
				}
			}
		}
	});
var $elm$core$List$foldr = F3(
	function (fn, acc, ls) {
		return A4($elm$core$List$foldrHelper, fn, acc, 0, ls);
	});
var $elm$core$List$map = F2(
	function (f, xs) {
		return A3(
			$elm$core$List$foldr,
			F2(
				function (x, acc) {
					return A2(
						$elm$core$List$cons,
						f(x),
						acc);
				}),
			_List_Nil,
			xs);
	});
var $elm$core$Task$andThen = _Scheduler_andThen;
var $elm$core$Task$map = F2(
	function (func, taskA) {
		return A2(
			$elm$core$Task$andThen,
			function (a) {
				return $elm$core$Task$succeed(
					func(a));
			},
			taskA);
	});
var $elm$core$Task$map2 = F3(
	function (func, taskA, taskB) {
		return A2(
			$elm$core$Task$andThen,
			function (a) {
				return A2(
					$elm$core$Task$andThen,
					function (b) {
						return $elm$core$Task$succeed(
							A2(func, a, b));
					},
					taskB);
			},
			taskA);
	});
var $elm$core$Task$sequence = function (tasks) {
	return A3(
		$elm$core$List$foldr,
		$elm$core$Task$map2($elm$core$List$cons),
		$elm$core$Task$succeed(_List_Nil),
		tasks);
};
var $elm$core$Platform$sendToApp = _Platform_sendToApp;
var $elm$core$Task$spawnCmd = F2(
	function (router, _v0) {
		var task = _v0;
		return _Scheduler_spawn(
			A2(
				$elm$core$Task$andThen,
				$elm$core$Platform$sendToApp(router),
				task));
	});
var $elm$core$Task$onEffects = F3(
	function (router, commands, state) {
		return A2(
			$elm$core$Task$map,
			function (_v0) {
				return 0;
			},
			$elm$core$Task$sequence(
				A2(
					$elm$core$List$map,
					$elm$core$Task$spawnCmd(router),
					commands)));
	});
var $elm$core$Task$onSelfMsg = F3(
	function (_v0, _v1, _v2) {
		return $elm$core$Task$succeed(0);
	});
var $elm$core$Task$cmdMap = F2(
	function (tagger, _v0) {
		var task = _v0;
		return A2($elm$core$Task$map, tagger, task);
	});
_Platform_effectManagers['Task'] = _Platform_createManager($elm$core$Task$init, $elm$core$Task$onEffects, $elm$core$Task$onSelfMsg, $elm$core$Task$cmdMap);
var $elm$core$Task$command = _Platform_leaf('Task');
var $elm$core$Task$perform = F2(
	function (toMessage, task) {
		return $elm$core$Task$command(
			A2($elm$core$Task$map, toMessage, task));
	});
var $elm$browser$Browser$element = _Browser_element;
var $author$project$Main$Input = 0;
var $elm$core$String$concat = function (strings) {
	return A2($elm$core$String$join, '', strings);
};
var $author$project$Main$defaultTickInterval = 10;
var $author$project$Main$input = 'yrr?\ngo??\nv???\n???\nr?\ny??yy??\n????\nvrr??\nv?g??o?\n?g?o\n???r??\no?\n??????\nor?b???\ny????\nb?\n??r\n??grr\n?o??\n?b?o???\n??o????\n?????\ngb\n??r?\n??\ngo??\nr???\ny????\n??\n??????\nv????o\nbyvv\n???bv?oy\ny??g???\n??b?v?y\n???g\nb??g???y\no??r\n???g\n?b\n?o\n???gr???\ny?g???\nyb??\n???\n???vg??g\nyv??v??\n????\n??g??\no?y?????\n???v??r?\nrog???y\n????y?\n??\n??y??yg\n?????\nv??\n????\n??\n??\n???y????\ngo???y\n??o\ny??y??\n???\nybg?g??\nby??\n?b\n??by??\n?y??\n?b????\n?y?\n?og?\n??\n??\n??v\n??y???\ng??rg???\n???\n?????y??\ny????o??\n?y?\n?y????\n?????\n??\n?yvg??y\n???org??\n????\ngrv\nv????g?\n??????v\nvg\n???g?\ny?v???\n??b\n??v??\ny???g???\n??oyg??\ny?r?b\no?g??b\n???\ny??gvb\nb????v?\n??rb?\n?????\nb??\nb???????\n??g?\n??bv?\nr?vro?\nv?\n?g???\n?og?\n????\ny???\no?rgv?\n??b\ngr?\ngb?o????\n???y????\nyr?\nr???\n??y?brbb\n??????\n??vgg???\nvoo???\n???b????\n??????\n?gy\ny?o\n??vr???\n??v?\n?b??\ny??\n???r?\n??o\n????b\n???r??yy\ny?\no??g??\noyr???\nrv?yv\n?vyv?gy?\n??\n???????\ngo?ob?\n??ry?\n??g?r?v\n??rbr?\n?y?\n???bgb\n??\nvr??g??\ngyb??\n?o?\n?v?b\n??????\nrg????\n?gb??\ngrr??g\n??????\n?g?v???\n????g??\n??g?\n???\n?bvgv?g\n??\n??o????\ng??y??\n?b???g\ngv?o?b?\n?v?rb\nyr\nr????g?\n???y??\n?b\nv??\n?r??v?\nv???????\nvbv?o\n?v??\ng?r\nrg??b?v?\n????\n????ogy?\n??o\n??????\n?bo?g???\n?r\n??\n?ygy\no?b?\ny??b\n??\n??\n??bv\n?????\nv?g???\ny??b????\n?g?\n???????\noogy??\n???????\ny??\n?v?yg\nr???g\n??????y?\n???\n???y?\nyg?\n???\n?????\n?b?????v\ng?????\n??\nb?\n??\ny??b????\n??\n??o????\n?b???\n?rbr????\n??y?\nb?r?v?\n?yyv?y\n??g\noo?y\nb?\n?r\ny??bgv\n??\nvb\n?y?????\no?r???\n?o???\n???y?b\n???g?y\nrbvr?\n?b?g\n??r?r??\n???\ngyg?\n??g??\n????gbg\n???\n????\n??b??\nrr??v??v\n?????\n???o?r?y\n?vy\nbr?\ngoy\noo???\n??\nyo\n???y?vv\n?obb\n???\nb???\nygo?y\nr?v???o?\ng??g\n?r???v?\n??g?o?\nvo?\n???\n???\nyv??y?\n??g?yg\n???????\n???r??\nr????r?\n????v???\ny????\n??o\n?????\n????\nb?\nb?y\n?v??v?\nov??g\n???v?\n?????v??\ny?v\n?????\n???v\n?????\n??go?v?\n?g\ng?b\nrb?\n?r?o????\nov?\ng????\nro?b?\n???o?r\ny?\n???r???\nr???yy?\n???o???\no?bo\n??\n????????\nb?\nboy\n???y?y\n???\n???????\n?v????\nr??vgy?\n???r?ob\n??rbv?\n????b?\n??\n??rv\n??\noovvv?vg\n??v?voy\ng?\ng??o?\n??\ng?????o\n??\n??g?\n?????\no?bgb?b\n?gb??bob\n?o??\n????r??\n??ybr?r\ngo?\n?bgoo??\n????????\n???\no?or\n?y\nrr?\n?y?b?gv\n??v?g??\n?vbo?v??\n???ro?v\n?b??\n???????\n????\nr?b?\n???\n??o?\nv?bv\nyy??\n?y\n???yro?\ngvg?\n????v?g?\n???y\n??????\nr?o?o???\ngg?o?\n?b????\nb?\n?v\n??yb\nr????\nr?\nor?v\n???v?r\n?go?\n???y??\nbg???\n??b\n??g??v?\nry????\n?bbyb\ngy???\n??\n?g?o??v\n???v\n?v????\no?\n?ob????\n?v??\no?v\n???\n??rr??o\n??r\nv?o\ng????\n???g??\n???rg\n?yy???\ng?r??o\n???vb\n?y???\nv???r\n?v?b???\no?y??o\n?yr????b\n????\n????yv??\ny?b??\n??y???go\n???b\nv??\n??????\ngor?yyo\n???\n???\n????b??\n??y\n?o???y\n??????\n???v?\n??\n?b?r?r?\n???b?v\nb??y???g\n?v?????v\nv??\n???\n?bv\n??g??v??\nby???\n???y??\n????gv\ny???????\n????\n??o???\n??\n?y?b??\n?????o\n????????\n?v?y?\n??b???\n????bg?\n??\n??????\n????v??\n?by\n?y??bv??\n?y??\n??r?o??b\noby?b??\n?g?b??\nb???\n?y\n??byv?\n?v?\n?o?b??v\nvyro?g?g\ngb\n??o????\no??b\n????y?og\n??\n?????\nby?\nvr?vo???\n?r\ng?b?o??\n?v?????\n??\no??r\n?bo???y\n?br??\nv?rgyv?\nv?\n???by\nv?o???g?\n??\n???\n?????\n??\n???\n??o\n?r\nv????ry\n?g?????\n???g\n??b??o\n?gr?brv\ngrb?y\ny??o?b??\nooy???\n??????\no?\n???????v\n?o???o?\n???o???\n???bbo\ng??y\nv???\nb?????og\ng??\nb?ov??\n?gr?\n??\nb??b??gv\ny???\n??g\nv?\n????\n?b?bg??\n??\n???\n?y?\n?????\n???g\nb????\ng?\nb???????\n???\ng??\ng?\n?g\nvo\n?v????\n?y??o?\n????\n??go??\ny?v??\n??r???r\no?\n?r??y?\n?r???\n????o??\n???vy???\n?b????v\n?g?v?r\ng??b???o\n?y??o?\n??\n?yr\n??o??\nory?g\n??v\n??\n?y???g\n?y?y??\nb??????\n?o??\n?b?b?\n?o?v\nogo?\n????b\nvbrbr\ng?????\n???\n??gyyo??\nvg\ngv?y???\n?by????\n??o???\n?g\ny?r\nvy?\n??y\n?yg\n?ry???y?\ny??yr\ng??????\n?g????\n?g?y?\n?b?b??\n??\nb???\nv???\n??r\n??r?\n?g???gb?\n??g?r?b\n?y?vy\n?????\n?r\n??v?\n?y?\n?????r?\n??y\nr???b?\n??\n?v\n???ob?vg\no?\n??r??g??\n?b?r?b??\ng??\n?r???r\n?g?y?o?\n?g??\nr??r?\n?????\n???????\n???r?rv\n????\n????\n?gro\n?r??\n????r\nrg??oo?\n???b??\n?gv??vvg\n??b?????\n??????\n??vvv??o\n??\n?g\n??????\nv?\nv?g???v\no?y?r\no??\n???r?\nb??g????\nb??b?o?\n?r???r?\no??r??y\ngo??v\n???y\n?b??o?\n??vo??\n?g??\n???bv??v\n?o?b??r?\n??????o?\n?vy?v??g\n???y\nb????b?\n?????\n?v???g?\n?rb\n?y?yo\n?b??\n??\n?g????\n??\n????o??\n??y??\n??\n??or??\n??y???\n??oo?\nbo\n??\n???\no?????y?\n?v?\n???ov?\n?????\n??gb\nvv?v??\n??y\nrv???y\n?o????o\n???r?\n??\n?v?\n?b?g?\nr?\n?v??\n?o?vvy\n??v??\n?????b??\n??y?????\n?r\n??\n???r?\ng?r????\n?b?bgb?\ngbg?bo\n?r?r?\n?o???\ny??\ng???\nbr?????\n?oo???\n??\n??o\n??r\n??o???v\ny?r?\n???\n???vg???\n??orv\nbo??\n??????\nob?r?\n????\n??\n????b???\n?b?rr??o\noo\nv??vy?v\nrb????\n???\nr??g?\n????v?\n?y?o???y\n??????\n??oo\n??g?v?\n?vb\nor????v\n???\n????\n?g???o?\n?????v\nr??g?\n?o??y?\n??g???\n??b??go?\n??\n??ry??\n??\n?????b\nv?vg?\n???????g\nbv\n???\n????\n???b\n???????\ny?o?gb?g\ng???y??y\nr?v?\ng??b?v\n??????\no?\nr??\n?y??v\n?yr??or\nvg\n??g\n??\n?gvr\n?y?\n?v\n???????\ny??ov?r?\ny????\n???g??\n??\n??v\n?????rby\nr???\no?vv??\n??y?yo?\n?g??g???\n????o\n?o??\nyb?\n??\ny?b?vbb?\n????b???\n???b\n?g???\n?r\ny?b??r\n?b?by?\n??\n???vg??\n?v?\n??r?v\ng???g?\n????g?y\n??\n?y?\n??r??\n??????\n?o???og\n??b?y\n?o?y????\n????????\ng?o?v\ng???\n??vvg\n???y???\nv???????\ny????vg\n??\n??v?\n?y?b??\n?y??\n????y?y\n??\n??\n?????\n??b??r\n???b\n???g??\nb?r?\nby?\n??\n?????\n?yy???r\n??\n??g?\n?b??\nro????\nvb?g?\n?y??\n?gr??\ng?????\n??gvo\n?ob??g\n??b\n??????\n?v\ny?v??y\n?r?bob?\n???b????\ny???vg\nv?g\n??????o\n?o??\n?yb??\n????\n?rb?\n??\n??\n??o?vry?\ny???gbb\ny?????\n???b??\n??g???\n?vg\nrb?y\n???\no??gy\no???\noro?\n????o?y\nv?gy??\n?vo???\no?g?g?\nb?or????\n????yv\n?b?b?\n???r??\n???by???\no?\n??\n????o\n?bo???\n?b??o???\n?gbb??b?\nb?g?????\n????\ng????b?g\ngb????\ng????g?\n??g?\n?vg?ogg?\n???g?rb?\nb?y??o?g\n?g\n??v??\n????v\ny???\nrry?\n?ogr??vy\n??r?\nvvg????\n?bvg?\n?yr\ng???\n??\n??v??gvr\n???b?g?v\no????\no?ro\ngyr??o\n?v?\n?y?g????\n?g???\n??oy???\n????v\n?????y?\n?b??g??\n????o\n??????\n??rbrg\n??????\n?b??g\nyy??o\n?g??\n?ybb?v??\n?r?\n?b?\n???g\n?????\n????gy?y\ng?\nr???y?\nr????\n?g\n??\n??\n??v???\n?b?????\ngb?\nb?\n?y?b?o?\n???g???y\nyr???vg?\ngbyb?gr?\n?bgyy??\ny?bg?\n?r??\n?o?\n????g\nv?????y\n???????\nrg????\n???v?oy?\n???r?oy?\nbv\n????v??y\n??\nr?y?vg??\n??????vr\n??rg\n??r\nog??g\n??vb\n??rr?\n?vyovb\n??\nr???\n??v\n???v???r\n?????\no??y????\nyg\nv?r\n??\ng?b\n??\n??b???\n???o\ny????\n?v?\no??g?\n???o\n????rgr\n??v?b\n????y\nb??\nrr??v???\n??\n?b\n?g?o???\nrr?grb\n?r\n??\nb?y?ov\n??o?r??b\ny???o?\n??bvo\n???b???\nvgbv\ng??bo?r?\n???g????\n???????g\n???yb?v\ngg??\n?y\ny?ov?\n????r?\n????\n???vb?\n??v?\ngg\n??\n??obb?\n?ovo??yo\n?bb?ro\n?rv\n??y??\n??\n???o\nb???o\noo????\ny???b?\nboy?\n???\ng?r????\ngb??g\n???r\n?y??\ny??\n?go?r?\n??bb????\n???\nb???gr\n???vg?\n????\n?????y\n?????g\n?gg?\n??o?gy\n?y??\no??\ny??g\no????og\n?g?\n???\n?bg???\nbr??y?o\n??ryy?\ng?br\n??\ng?gv\n?g\n??\nbg???\nyr?r\n?r?o\n??\n????r?\n??y?\n?yg??y?\nr??\n????\n?o?\n??????\n??????g?\no?\n?v????\ny???b??\n???\n?????b?\ny?????\n?y?\ny?\n?r???\n???b?\n????yo\n???y?g\n??r?\n?o?\nog??g?\no?v?o\n?o\n?b?\n?v?b\ny??bo?\n??????\nvbo?\nv??og\n???????\n??\ng????r\n?o\no?or\n?r????v\nor?\n???\ngy?\n???gr??\n??\n?v?gb?\n?v??y\ny???\n????\ng?\n??b?\no??gb\n???rr?y\no???\nv?\no?????\n?yg??\no?o??g??\n??\nbv?yr?bo\nr?g??g\n?vo???\n??r??vb\ng?????\nrb?\nv?r??v?\n???\nro??????\nov??b?\nrr?y\n??yg????\nb??v\ny?yoo?\n??\n??yy\n???\n??\no??\nb????\n?b???\no??\n????bg\nbbb??v??\n????\nrb???b\n??\nrvb?\n??o??\n?r???vr?\n???y\n?vvg??\n??\n????\ny??????y\ngo??b?\n???gvy??\n????\n?b\nrb???og?\nv????v?v\n??g?g???\nv?r\n?vgy??\n???y??o\n?????\ny?gr?\nrv???\ng????\nvv\n?y??\n????y??\n???\ny???\n??\n???\ng?o\n?y?b?r\n????\n???gov?y\n??byv\nv???b??b\n?????r?\n??????\nb?o??v?o\ny???g\n??yv\n???\n??\n?????y?v\nrg\n?o??\n??????b?\nbr?\nvg\n??yg???\n???r??b?\no????\n?b???g\n?vg\n??gg\n?byv?o\nr??g?\ny??g???\n?o??\ng????\n????\nvr?g??\ny???b?\ng???\n????\n??\nb??\n???\n????rby\n??????b\n??o?y\nror?rv??\nv?vy\n??g???\n?v???b?\n?g??\n???or?y\n??\nog?ry???\n??ro?y\n??g?bg\n???????\ng???\ny??????\n??\n??\n????\n????b?\n?y?g?\n?ggr??\ny????\n????\n??????\n???yg??\n??\n?o\n????\n?v????\ng?g?????\nbg\nb?yr\n??b\n?o?\n?????v?y\ny?y???\nr?\n??rog??\n?vy???b\n?vg?r\n?o\n?b?ggv\n?rg?v\nbvo?yv??\n??r\nrgy??\ngv\n???\n????\ny????r?\n?ogvo\n?yv???\n??\no?\n??r????\n?y\n????\ny?y\n??v\n??\ng???\n?g?o\nrvo??\no??or\n??br?\n????\nv?b?????\ng???\n?ov??vg\nybb??\n?????\n????b?\n??gy\n?rv?vb??\n?y???y\n??\n???y??\n??\ngo?v?\n?y?\ng??r??\n???b?bb?\nvg????\no???\n?g??\nr???\n????g\nr??\n???grr\n?????\n??yob?\no??\n??v??\n??\n??\n?vv??b\n?y?b\n?b?o???v\n??o?\n??v???\n???b??o?\n????rb?\n?????\n???y????\ny??\nog???\nrrg?g?\n?ro?????\n??\n????\nrv\nr??ov?\ng?ry\n?g???\nrry??\n????\n??yooo\n?y???oy\n???\nrvv\n?o???\n???v\nb?y??o?\n?v??\n????\n?bg\n?yrv??\n??v???oy\n?o?\n??\nr?\n??yv\n??\ny??\n?g\nyy?bb\n?g?o?\n?g\n?r\n?g??\n?rg?b?\n???\n?????ry?\nb?o\nog??v???\no???\n???b\nv??vg\n?vb?????\n???b\n??g\n?vy?vvb\n???\nby????\n?bbgy?\ng?vvo\n??\ng?\n??\n????y\n??b?\ngo?????\nv???b?\n??o???\nr?o?bbr\n?o?rv?\nb??g?\n???o?\n??v???\n?o?y???\n?o??\nb??g??y\n???y???\n??????\n??r\ny??v\n?vg??\n????yob\nb?????b\nv?o????\nr?\nr????\n??v?\n???v\n?v\n??o???gg\n??????\n?o??b\n?g?yr???\n?y?r??b\n?????g\nb??b??r\n?r?\n?ogg???\n??y??\n???og\n??g?\n????\n????or?\n??o?o\n??????\nv??\n?b???\n??\n????\nor?\nb???\ng?rvg???\n???\nyg?????\n??\n??????b\ny?????\n?o\nv?\n???y??by\nry?????g\n?gv\n?r\n?yv?g???\n???y??bb\n?o\n?o????g\ngvo?v\nb??o?\n?o\n?v???b??\no???\ng??\n??\n??ov?r\no?o?\no????\n??????\no??oog\no????\n?ry\n???b?\n???\nyb?ov?r?\n??\n?y?v??v?\n?goy?o\n?g?b?y\n??b?\n??\n????b?gg\n?r??????\n???\n???\n??????r\n?ro?????\nyy???\n??y??\nr???\n?gy???\n?ryy?\n????go\n??ry?bo?\n????v\n???b??g\n??y????\ny???\n?rb\n??g?g\no???????\n????\nov?o?\n?????\n???o??b\ny?b\n???\n?y?\n????\n?b?b?\n??b??vo\n?rg??\n?b????rb\n?v\nb????\ny?gr?v\n???\n?v??y?\n?vg\n??rg?\n?b?\n????o???\ngo\ny????\n?r?vy?\noy?y\no??rbr?y\no?y??\n????\n??o?g??\n??g???v?\n??v???\ngyy??b??\ng??????\n???yv?\nr??\no??o??\n???\n??y\n??????\ngy?r????\n?????\n??y???\n??\n??b??\nvb?\nr???\n????\ng?????\nyvv??oyg\n???????\n??\n???y?bo?\n?gy?ogg?\n???\n??b?o\nv??\nvob?b??\ng??bo??\n?????\ny?\n?o\n??\nr?r????\n?y\n?brb\nbv??\ng??g??gg\n?by\nv??r?\n??yyb?g\n????o?b?\nrgy?????\nv?yg???v\n??\n????\nb?r\n????\n?b\n??g??b?\n?g?\n???y\n?b?b?g?o\n?y??\nr?\nr??y????\n?r??\n??vv??\n???y?\no??\n?????y\n?bo???y\n?????\nr??yr???\nb?\nb??vr?\n??\nrogy?\n????\n?g??b?\n????v\n???\nb?y??\n???g?r??\n????\ng?????\n??\ng??r??\n?g?by?\n????o?\n?g?\n??g?g??\n?v?b????\n?g?bgo\ng?gv\ng?v??\n???rb?\nrr??r\n???????r\n???v?\n??r?o?\n??g???\n??r?\nb???y?\n?g?v?\n?g\ny?b\ngv\n??g?r?\n???\n?gyr\n?bo???r?\n??bo?\ng????r??\n??????b\n?y?????\no??\no???\n???\nr?o????\ny?\n??vb???\n?v?\n?g?b?b\n???\ny?ov?\nv?g?gyb?\n?v?\n?g??gb?o\nb?go\ng?\nr?\nv??????\n?g\n??\ny?\n??y??\n??y?\n?o??gy\n?????\nr???\n???\ngb\nbb??\nyy???\n?????\n?g\n??y\n??\n??v??\ng?\n?b?g??v\nbg?y?yy\nob\ngo?ry\n???ry\n???g\nv?\n?vb?\n???\n?b\n?o?r\n?????o\n??\n????\nv?r????\n???v??b?\nv?v?????\ny?v?????\nog?g?r\nr?\n??b?ro?\n???b?v?\n???r?\n?v?o\n?????\ny?gr??rr\n????b??g\n?y??\n?????yo\n?gv???vg\n?b???\n????????\no?????\ng???g?\n?g??????\n???gr??\n??\n??\n?ro???\n??\n?y?v?g\ny?\n????\n??oog??r\n??r???g\n?br\ny???\n????\nr??b??o?\no??o?v?\n?b???\n???\n?b\nvg\n?v???\nr??v?\n?bo?g?v\n?y\nv??gb?\nby?r?g\ngb?\ngy??ovv?\n??g?b?\n??????\n?????\n?v????g\nr?????o\nvo??y\n?b?\nb????rv?\n??ygb\nog????\n???\no?o??\n??y??ob?\n?o????yg\n?r??o?gb\n?v?v?r\n?yy\n????gy\ngob\nrry?bb?\nr?vo??\n?o?b\ng?rb?v?r\no??vv??g\n????????\n?g\n?ro???\ng?oy\n??o??y?\ng???y\n?r??\n??\n??b??\n????\no??o??\n?o\n??????g\n?b??\nr???\n????o?\ngg?\nr?????\n???o\no?r?y\nr?v?yr??\n?v?\n??\n?g???\n?bo?vg?\nrv??\no??rb\ny??\no?????\n?b??\nrbb\ny???\n?o??vy?v\nyyv??y?y\n?yro??v?\n???byv?g\n??\n??y?\n??????\noo??o??\n?????v?o\n???\nb????b\n????\n????\n????????\n????\n??o??b??\nob??????\n???g?\n????\n????o\nrb?y?g?\n????g??v\no?????\nb?bv?\n??y\no?g\n??o\n?g?\n?v?????\n?????rr?\ny??\ny????g\nbbbo????\n???\n?y?\n???????\n??\n???o\nrvg?bg?\n?og\n??y???\n????\no????\n???\n?????v\n???\n????\n?r?\n?vo?\n??b?r\n???r\n?y?og?vb\n???y\nry??\n???r???\no???\ng??o?\ny?boy\nbyy??\n?b?\n?bg??\n?bb?yv?b\n???y?\n???o??\nb??\n?????y\no?r?v?v\n?rv?b?\n???g\n?vr?gb?\n???b?obo\n??o?rb\n??o??v?\n?o????\ng?\nr?r\n???\ngy????\n???????\nrg?\n?gv?\n?v?g???\n???\n???????\ngy?b????\n??y?\n?r\nb?ovv??\n??????\n?b?\n??g\n??\ny?r\n???\n?g?\n?by???\n????\n?b??g?\nv?y??b\n?????\n?bo?\nb????y?\no??\n???\n??v?r\no?r?yv?\no???\n?v??g??\n????????\nrg\n?o?o?\n???????\n??rvgg\n?ygvoo?\nrrr??\nbyo??b\n????y??\n?????\n?gvby???\n??bgy?\n?r???\n????\n?g??y?y\n?o\n??\n?y\n??\n?y\n??bb\ny?y??\nrg??\n??\n???gr???\n??\n?????\nyb????y?\noyro\n??r???\n?o?y??\n????\n?v?\n?bb?y\n?o\n?????\n??y????v\n?y?y????\n???????\n????????\nv??o??\nb?g?o?gv\ny?????\n???g?b\nb?b?bgg?\n?r??gvy\ng?rr?\ng??\n??\n?gr??g\n?b?????\n?????\ngv????g\n??g??\n????????\n???g\n???g??\n?y?v????\n????\n?og??yvy\n?v????\n?br?\novb????\n????v??\nooy???\n???\n????b\ng?\n??g?\n?????\no?y??\nb???\no????\n??v????\nb?\n?????\n?o??\nry?y?y\n???\n??bvb?go\nr????\n?b\n???\nb?b??\nrgvv???\n??b\n?o?y?\n?vo\nv?\n?v????\n?v?yg\n???????\nb???\n?r\n???\n????\n?y?????g\n??r?r?y\n???\n?????v\ng???b\n???\ny?g?\n??\n???yb?\n???\n?????r??\n??r??g?\ng??\n?b??r?b\ng?yv???b\n?oo????\nor\nyov\n???v?\n?b\no??b\n???\n????\n????o?rv\n??\ny??\nr?r???\n???rr???\ngv?????\n???g\n???\n???????\n?g?g?\ng?ogg?\n????\nb????\n?rvyov\n???ry?g?\no?\nr??v\nv??r\n?g??o?\n??y??y?\ny????\n?v??b?v?\n??\nvb?y???\nyr?v\nvgv?og\nbg???v??\nv?v\n?gr??\n??b\n??r\n???y???\n???????g\nbb?g????\n??r\ng?r????\nr?r??ov?\n?o\n?????y?o\ng?????\n?o???\n?o??v\ng???o??o\n??????\ng???g??\n????b??\n???\n?r??\n?b?????\nov??????\nb?bv\n??y?????\n?v???\ngvg??b?o\n????g?y\nob??\n?r??\nrvo???g\n??go??b?\nv??\n??o????\n??o????\n?g\nov??????\no???v?\n????\n??y\nr?y????\no??\n???bb?rb\n?o??????\n??rbr\n??\n??o?v?y?\ng??????\ny???\n????ogg\n???r?\no?v??\n?g??y\n???gb??\ng??gb?g?\n??r?\n??\n??\nggryyy\ng?\n??b??o?\n??g??\nb??v??\nr?r??r\n?o???\n????\n???????v\n?????y\n??v\n??????rv\n??o\n?v?b\ny?\n?o???b\n????\nyr?\n?yr\n?????o?\ny?v???\nrb???y??\n??g\nvg?r\nr?\n???\n??y??\ny?y???b?\n?oo??gv\n??v??\n?b??\no??\no?\n?b\n?yb?b\n?grr???\n??????\nrrog?o\n?r???\nob????\n?????g?r\n????ryv?\n???y?\n???\nv?vg???\n????vg\n?v?????\n??v?o\n???\n????\nb?\n??????g\ng????ov\ny?vv\no?????\n?y?gror\n?y????\ny????yr\n?????\n?vbgyv\no?v\nr?yro?\n?b\n????r?\nr?o???\n???o????\n??o???\n???yy??\n???y\nrg??\n??\n????\n???r\n??o?????\n?y?bo?\n???o\n??\ny??\n???\n?bo?b?\ny?\ngb?bb\nb???\n??\n??\n??rbr?\n?br?r\n??\n?b??\n??\ng??v??r?\n????\n??\n?gb???\n??bvy?b\nyo\n??y?o?\nrbvy\n??gv\n????????\nb?\nb?y?\n?g???v\n?y?bv\no??r\n?v??????\n???v??y\n??\ny?o?\nv???y\n??r??vy\n??\ng?\n???v?\no????\ng?y??v?\n?g??yb?\nr??????b\n??\nb???g\nv??????\nvby?r???\n?ov?bo?\nby??\n???o?g\n?g????\no??\nvr?\ny??o????\nv??\n?????\n?v????r\ng??b?\n?g?\n?g??ob\n????????\n??o??\n???????\ny?\n????\nv??g?v?\n??\n????y??o\n???gy??\nrg?v??\no?b?r\ng??y??\n??r??yr\n??g?by\n?y\n?????r?\n??oo?\n??\nb?vg??\ny???b???\n??\n??y??r?\nrv?y?o\n???r\ngy?\n?v\n???bb?\n??\nog??gor?\ny??o???y\n?y????o\n?y\nr?????\nby?vr?v?\n??\n???o?b\nov\ng???v?\n???????\n?b????\ngg??ry??\nvy??r?r\n??\n?g???\nr?????b?\ng???\ngo?\n??v?g?b\n??\n?????g?\n?y??o?\n?o???v\n?o???y\nv??\nby?ryyr?\ng???v??v\n??????\n??ov???\n??\n?r\n???\n?vo??v?\n??v?r???\n???\n?o???\n?oy??g\n??\n????v?r\n???\n??????\n?b\nr????g\n???b?\n?v\n???v\n?y?o???\n?go\nr?o?\n???????\n???????v\nvgb?g\n??o\n??yo???\ng?\n?????\no?b\n??r?g?g\nob?go\n????vyv\nb??vyg??\n??\n??y??\n??\n?r?\n?y\nvgy?\n???gr\n?????\n???\nb????yb\ny?g?g??\nbg???\n?brg?\ng?????b?\nrr??g??\n???o??\no?r??v?\n??\nov???\n?r??????\n?b\n???rg??\n??o??\nv?o???r?\n??\n?y?b?\nr??bvgv\n??\n?ro????\ng??oogg?\nv?r?r??\n?????\n??\n??v?y?\n?????y?\n?b?g?\ny?????r\nry???b??\n???\n??o?\ny?byo?\ng??????o\n??????\n?b?\ny?????\nvvv\ngv?o??\n??\n????g\nv??\n?g???v?\nb??\n???b\n?v?\n??b???\nyyg?b\n???oog\n??rggr?\no?gr???g\n?v?v?yr\nyoby?o?\n???\n?b???b?b\n?y?v?\n???o?\nb????bv?\ng??\nog\n?????v\n?g?\n??\n???\n?ggbb??y\ng?vv?\n??\n???\n????\nry\n??by?o\n?v????g?\n??b\n??o?\n???\n????b?r\n??r?o???\ng??g\n????\no?b\n?o?????y\ng?o\n??b\no???v\ny?y\nryb????\nv?gvvr?\n???????\ny?\n???????b\n?rb??b?b\no?\n?g???r?\n?r\n?o?????g\nv?v?\n??????\n???yo\n??y?y??\n?g\n???gg?\n????o?\n?gb?b?\n??g\n???????y\n???g\nr??y?y?\nrbrgog??\n??o\n??\n?????o\n?y?ro\n???\n?v??\nr?\n??rby\ngvg??\n??\n??????\no?g?r?\ng??b?r??\ng????\n???ybyy\n?bb?\n?r????ov\n?bv???\n???\nryy?\n???\ng????\nr?\n?vr?y??\n?ygy\n?g\n??\n??o????\n???\n???v????\n???\n???b?\n???og??\n?o??\n?b??v?\nrogoo\n???\ny?ob?\n?b?o?\n?o??\n???r????\n??\nr?b?bgy\n?v????\n????\n?v\n??b?bv\n????o?\n?o?????\nbv?y???\n??v??r?o\nyo\nv??vvo\ngbb\n?????g\n???o\n?rgy?\n??bv????\nb?rv\n?vb\n????\n???\ny??\n?????o\no???\n?b\n????y?v\n??\n????\n?o\nr?\n?????\n??y??\n??r\n???o?v\n??v????\n?oo?g\n?r?y????\n??o??\n??\n?b\no???\n???vb?y?\n???\nb?b?\n??o\n?r???r\n??y?brbr\n???b\ny?y\nog??v\ng?r???\n??rv??\n??\nr????vyg\n??\no????o?\nrb\n???r??\n?g???y\n??\n???\nr?yo\n?y?gv?y?\nbvo?g?g?\n??\n?g?vv\n??v?gy\n???\n??b\nv????b?\n?y???y\n???b\n????o?g\n???\ny?????\ny?\n?g\n?b?r?\n??g?o?\n??????\n?v???b?\n????\n???????v\ngboy\nbyy?v??\no?gg???\n?v??o??\noy\n??o?\n???v????\ng?g?????\n???v?b?\nb???\n???\n????v??\n???\nv???\n???\n???y\noyvb?\n?b\n?y?g??\ng???g\n?????o??\n??yyb?\n?rvv?\n???gr??\ny???\nrvry?\n???v??\n????\n???\ng?????\n?o\n?r???\n???\nbyy??\n?o?\nb?\n???yr\no?\n???byv\n?v????y\ng?\n?v??b?\n??g?g???\n?r?yb?\nog?r?vy\n?rbroo\n????????\n???r??\ngr??y??\ng?o?g\n??\n???o?g\n???bb\n??b???\n??\n??y?g?\n?g?r??\ng?????\n???????\nby??\n??\n??\nb??v?gg\nb?\nv???rb\ng??????b\n?????\n?g??b?\nyv??????\ny?r?\n?r?y???v\n?b?????b\n?????\n?v?\n????b?\n??\n????\n?v??g???\ng?v??yrr\no???g\n??????\nv?r?\n?g??v\n?????r??\n?y\n??or??\n???\n?y???\n???\n?b????v\n???\n??\ny?\n????\n?b????\n?g???\n??\n???y?v?\nvg?v\ng????v\n??g??g?\n???b??g?\n????\n?b???\n????\n?????r??\n?y???\n?vg?\n???\n??\n??bg?y?g\n?bb?\n???b??\ng??y?b?\n???rb?g\nv?\n????\n??gr?\nv?gy??y\n?????\n???\n?v\n?r?\no???\n?v?\n???????\n?bo?rg\nv?b?\n?b????y\n??r?r\n????b?r\n??b\n??\nv??r?\noy\n?????\ng??g???\nr????\nb?r\no??o??\no?????r\n??????\nbg?r\n??g\nr?v?r?\n???b??g?\n????yy\n??\n??\n??\n??r\n?vgo?\n???????\ny?g??y??\n?v???\n?????y?v\n????\n???r\n??v?b\n????\ny?y\nv????v?\n??yg????\n????g??\nggr???g\n?b????v?\n?o???\n?????\n??rv\n?b?o?b\n??o????\n???o?\n??\n????\n??gb??\ngv????v?\ngb\nb?\n??\n???g\nb?g?y\n?o???g\n?gr?\nrb?????v\nb??o????\n??g??\n?b???\n???r\n????\n??r??r?o\n?yyg\n???o?o\nb??bo?\n????g??y\no?\nv?oy??\n????\n?ybo?g?v\nv?v?rry?\n??y?g\ny?????\n??\nb?\n??b?o??\n??bbg?r\nbr??\nr??v???\n?g\n????v???\nb?\n???y?g?\n??y?\n????????\n???b?og?\ng?\ng?r????\n?o??o\n???o??r?\n???y\nb??rgo?\n???o?b\ng??r?\n???\ny?\nro?o\n?r??r??\nr?rb\ny???yv??\nyo??????\n???v?r?\n???\n?????r\nyvbr?b?\n?????\n??\n?????v??\n??y\n?r???y?\n?ror????\n??b?v?\ngyyo?yg\n??\n?b?\nr???o??\n????\norv????\ny??vv?\n??b\n???g???\norbv??\n?v??o\n?o?o???\ng????b\n??r??ogo\n?vr???y\nvor????g\n????????\n?ob?v??\nb??vg?y\n?o???b?\n???b?b??\nov????\n???o??v\n?rv??g\nb?????\ngg??\nr?????\n???\n??????b\n??v\n?vb??v??\n??y??\n????g?\noo\nry?\n?ov??y??\n????\nr????y??\no???by\n?r?yr?\ny??\n?v?????y\nr?\no??g?r??\n??b?\n????\n??\ny??????\n???v\nbb????gb\n?????o?\nr?by\n????o\n??brv???\n???o\n?r???\nv?r?v?y\n?????\nv?\n?g\nb??y??\n?o??y\n?o?r?v\n?o??\n?????\n?????r\n???y??y\nv??\ny???\n?or\n??\n???gvg\n???g?v??\n??\n?y????vg\n???????\n?y?\nv????o\n?v?ygb\ny???y??\noy\ng???br\n???bg?\n??\n???\nyro\n??b?\n??\n?o\n?b?\n?rb?\n??o?g???\nby???y?o\n??\n????b?or\nov??\ny???g?g\ny?????\ng?gyv???\n?r?????\n?g?\n?g?b?b?\nr??gv??\n??oy?\nr?bo\n????vb\n?bbv?r?\ny??vv?g?\nb??oo??\n?g??????\n??ro?b?\nr?y?y\n?o\nr???gy\nr???\nb?y????\n??????bo\no??rb??\n????\n?????b\n??y\no??ro?o\nrv??v?\n??\n?rg?\ng??v\n????o\n?g?\ngo??\n????bb\n???\n???y?r??\n?oy?o\n???g?\nyo???\n?gr??\n?????\n????y???\n?gg?\n?????\nyb?bg\n?????\n?????\n????\ng?????\ngr?yg?\nbb??\n??\n???b\n??vo?\ngbg???\n??bg???\n?g?\n???g?g??\n????y\n????\nyrr??\n??\n???y\n??rv\nr???\n???b?\n?b?\n??\n?yr????\nv???\nv???v?\nrg??\n??v\n??\n??rr?\nyr\no?y??\n??\n??o??\n?gb\n?v\ng??y?r?g\no?gy????\n?v?????\n???b?b?\n???\nv?g?o?y?\n???br?\n????v???\n??o?g?\ny??ov???\ng????v\n?y??\n???g???g\nogy???\nyv???v\nyg\n??\ny?g\ny??y\n?b\n????y\n?g??????\n??\n?????g??\n?v?y??\ny?\ng?gy??\n??\ny?\n?b?g\n???gb\n?b??\n???\nb?y???y?\n??o?r\ny?v\n??????g?\n?r\nv?????\ngbb?????\n???\n??rvgo?\n????r\n?oyr??\n????????\n?????rv?\n?????\n?g\ng?r??r?b\n???g??\ng??v?y?\n?r?r?yo\n?b????\nvg???\n???v?y?\n?r?\n???\no?y\n?v??oyg?\n?rv?g\no??v?o\n?v\n?y??o?\n??v?\n?g?\n???b??y?\n????o??\ng?o?\n?????\nr??\n?y???y\n????y?\n??b?\ng??o???\n??????\n?g?b?\n????y?o?\n?y???\noogo????\n????b?\n??\n?v??vg?\n?b????\n??\n???\n????\n?y?\n?v\nb?b\n???b?v\ng?\nb?????o?\n???\n??r?\n?b?yry\no??yg\n?v\n?g??v\ng?o??o?\n????r?\nob??r\n?o???\n?????b\n?g????\n??b\noo?o??g?\ngyobv?\n?????\nyg?\n?y\n????\n???????r\n???vy??y\n??\n??r???b?\n?b?obv?o\n?bgrrb\n??g?oovv\n??v?vy??\nv????g?\n?o\n??g?????\nb??\n??\n?g\ng??\n???o????\n???\n????b?b?\no???o???\n?yy?y?r\n???o????\noo?g??\nry??\nr?r\n???o\n??vy?\nr???\nrb?\n???\nyv?gyor\n??\n??\n??y?\nv??o?v?\nb?gr\n????\n????y\n?r?b\ny?rb\ng??\n???\n?vy?vr??\n???yr?\nr??g?\n?????\nrgy?????\n?o??\nb?????o?\n?gg???vb\n??o??o?\nvb???r?\n?g??g?\nrb???\n??rr?\n??o?r\n??g?b\n???r\n????\nog???\nrry??vo\n?bby???\n?v?\nvg?gv\n?by\nv??b\nv???\n???o??\n?bo????v\n??o\n??\n???\n??r????\n??r?v?\n?b\nbb?\n???g\n???\n?yr?\n????\n??g?r\n?b\n??????\n?????v\n???r???\n?go???\ny?b???\n???v???\n???\n?or\n?y??vyy\n????\n????\ny??g\n?v???v\ny???\n?v???\ng?y\n??\n??\n????b??\n???b\n???\n???byb\n???b\nbb??\n????g??\n???yo???\n???y?yo\ny???\n?v??rrv\n??y?\nv???\n??g?bb\nv?\n?b?\n?????\n????vy?r\ngv????r?\n???\n??r?y???\nv?????\n??\n?????v\nog?g???\ng?vv??g\ny???\n??v??\n?bg??rv\n?????bg\n??\n??\ny?by\ng??ybv\n???y??b?\n?b?\nb????y??\n???\n??\n??bb\n?ov?y??b\ny?v??\n??o?\n??\ny???r??\n??gg?\n?v??ovr\no???\n?g??yv?g\ng???g?\n??\n?o?rg??\n???g\nr??\n?b??\nr??\ngg?yg?\n??\n?r??b\n????\n????b\n???r?y\nv?v?\nggv?yvo?\n???\n??y?r?\n???r?\n?bg??yy?\no?rv?y\n??\n??\n??\nb?y\ng??yr?r?\n??????r\n?brv???\n??y??o\nb??y\no?\n??\n??o????\nvov\n??r\ng?g?\nv??vb??y\n?o?o?g\nor?ybb\n??v\nr?v??\n?br??\ny??gg??\nb?o?\n?????\n????o???\n???\ny?v??ggv\n?g?b\n?????\n??\n????\nyg?y\n?g?\n?????g\ng?g??y\ng?????o\n?r?o?v?\n?og\ng?\n??\n??v???\n??????b\n???\ng?v???\n?y???\n??yr??\ny?o\n?r??\n??r??\nb???b\n???\n?bv??\n??????bv\n???\nv?\ngg\nvrr\n????\n?vvo??\n????r\nogy??bo\n???r?\n??b??g?g\n?b?\n??o??\n?????\ny?y????\n??o?\n??g???v\nog?\n?b\nyor\n?vb???\n?v?\n??\n???b\no??y?o??\n?????y??\n?v\nbyg?o??\n????\n??g?rrv\n??b???\n???\nr??????y\nr?\n??go?v\n??????\ng?b?\n?yy??bb\n??g?yb??\n???\n??b?ry\ny??\n?????\ng???\n??r?v?g\n?yv????\n?????bv\n?ryov\n??v?r\nv?o???\n?b??\n?r?\nv?b?o?r\n???yv??\n??go?r\n????\n????\n?y\nrrr\n??\n??g?y??\n????v?r\ng?gbg?o\n?g???\n??b?\nb?r??\n??o???g\n????r?v?\nr??\nv??\n?rg\n?????\n??v\n?y?y?\nv?rv?\ngobb??\n?bvb?ygo\n????vv\n?v\n?????\n???v\n?g???r\n?????\nob????y?\n??\nrry???\n??\n?g??\n?g?oog?\n???g?b?\n??r?????\n?y???\n??????o\n??r?o?\nv??b?bo\n?bvg?v?\n?v??gr?\nbv\n?????\n?v??yvv?\ng????\n??v??\nb?gy\n?????og\n?????bv\n???\n???\n??ov?g\n???\n??ob?o\ny?\nv??\n???b?\nb???\n??v?b\ny??b????\n?b\no???\nooo??g\n??y?????\n???\n?ygyry\nb??g\n?v\nv?v\n??\n???\n???\nv?????\n????b?\nyr???bv\n?????r\nr????\nr??\n??vyvg?\ny???\n?ygb??\nr?y??\n??o?\nr????\n???g?\nry?r?\ng?g??\n?r?????\n????????\n?g??\n?y?y?rb\n??o\n??bg?\no?\ng?v?y??\n??\n????o\n???\ny????\ny??y\ng?g?v?\ngy?\n???\n??\n???r??\nr??\n??b??\nr??\nyv?\n???yy\n???????\n?ooo?\n????\n????y\n?y\n?y?o?\n?v???r\n??\nvrgy?o\n?y???g\n?b\n?o?o?\n??vg\ng??rv??\n??\ny?????\nb????o??\nrgo\nr?\nv???\n????go?\no?\n??g??g?b\nr?????\ng?\n????\n??\n?vo\nr???b?yb\n??v??\ng?\no?yv\n??b\n??v??y\n??\n??ob\n??\n???\nv?\n???v??v?\n?rr\noy??y??\n??????ov\n???\n??r?yr?\ny?y?bv\n?y??\nb????\nvbg?vo\ng??y?\n???vb\n??oo???\n?o?????v\no??\n?r?g??\ny?\n?o??y\n?y\n?r\n???\n?y???\n??b?r?y?\ny???go?\n??y???y\ngo?\no??\n??\n??by???v\nbb?bg?gb\nb?y?v?b?\ng?????y\n???\nb?\n???by???\n??\n???\n??r?\n??\n???vg?\nv??g??v?\n?b?o?\no?g\noy?b?\n?o?g??go\ny?\nyog??\n????o?y\n??v?\n?v??or?r\ng??g\n?gr??gy\nv?\n?ygy??\no???\ng??bg\n????y?v?\nr?\n?ov?\no?g????\n?y?\nv??gy\n?y\nbr?\nbob\n?????bb\n?r??vb\n???g?\n??y\n?r??v?\n???b??\n??\n?vvy??\n???g?\n??v???\n?r??\n?????\n?yvo\n???\n????v\n????rg?\n?b???rg?\n?b??r\n?v??\nv???oo?\nr?r????\n??v?\n?b?vy\nrgyvgvv?\ng???\n?o?r\n??\n?y?br\ngr??ro??\ng?g???\n?o?\n?rygyry?\ngb?yg?\nb??\n???b?bo\n???r?\n?vgrby\n??yb????\ny???r\n?ro\n??\nbyvo??v\n???g\n???o????\ny?\no?obg???\n????g???\nv?b\n????\n??r\no?g?g?y\no?\n?o\n???o\ngyb\nog????\n??b\n????g???\n??by????\n?g???\ny???gg?\n????\n??g?\n??y???bb\ny????go\n?v\n???\n??bg\n?og?????\n????o\n????gg?\ng??b?\n?v?r\n?y\nr?\n???o\n?rryv?\nr??bv??\n?rb?v??g\n???\n??\n??b?o\no??y??\n?r??y\nbb??\n???yrro\n???\n?y\n?r???v?\n??v?b\no???gy\n???\n???g???\n???v?b??\no??\no?v\n?g????og\noo??orbv\n?????v\n???\n??g?o??\n??o\n?o??\n??\n??\nb?\nov???ro\ng?g?b\nb?o?\n?r?\n?yvb??\nv?gv?y\n?gyy?\n??\n????o?v\ngy?v\n????\n????\nyb?b???\n???b???\n???g?\ng???rb?\n?v?\n??b??bg?\nr???\nyyv????g\n??\n?y\n???\nr??\n??g\nv?\nr?\n?o\nyr??b\n??r\n?gvvbo\no??vgo\n??\n???rg?y?\n?vr?bb?\n?v??\n???yrvg?\n??\n????\n?????\n??\nbg??g?\nogb???y\n?rr??v?\no????r?\n????????\n?vy\nbr???yo\n????????\n??vyrv?\n??b??o??\n??y???o\ny??\n??\n??\n???????\nrv?gvo??\n?r??\n??\n?yy?o\nyb\n???????\n????g\nbb??????\n????g?\n???g\n?b?????y\n?o?r\n???\ny??gor??\n?vog?b??\n?b?gb??\n?v\n???r??vv\n??\noog\n??yy?\nv???\n???br\n??g?b??y\n??v??\nggg?brb\n?????\nv??\ng???gg?\n??robb?y\n?v\n??\n??o???r\n??\n???????\n?b?g\no??\n??v?????\nr????y?\n?v?\n??g?\n???y?yb?\nr???v?vv\n????\n?v??gy\ng?\nbr?\n????y???\n?bvb?\n??\n?r?br?g?\no??v?y\n???\ny?o????\n?g?\nro\n??g??o\n????g\n???g\ngor??r?\ng?g?\n????b\n??b\n??r??\n?????\nr??yg??r\n???og\n?b??\n??g??\nr???\n???\nr???o?v\n???v???\n?y??\n??\nv?g\n???\nvb???g?\n?v\ng??\n??r?\n?????\n??\n????\n?yrb??r\n?b?????\n???\n????\n?y?y\n?yr????\ng??r?y\nv??\n??o?\nyg?????r\n???o?g?\n?g??rvb?\nr?y?\nov\n?bb?\nb???g?\n???\n?bv\nbo??r\n??g?????\n?g\n??g???o\n??\no?????\n???\n??\nvo?????g\n?b???g\n???\noby\n????v?vg\n??????o\n?oy?\n?b???\noov\ng???\ngrroy?v\n?rv??g\n?b\n?o??\ngg?o\nr??r??\nyyy???yr\n????\n?g???y??\ng??y?r\no?v\n?go\no?ry????\n???\ny???????\n??????\no??y???\nrb\n?r??\ng?g\n?vb???\n??y?\nov??\n???y\n?b?\n??og\n?????\n???????\n??by\n????\n??\nbyy??b?\n??y\nrbry????\n?v\nby??o?o?\n??v??rr?\nv?y?\n??g\nb?r??\n??vy??\nyo\n???????\nbvy?\nrg??\n?o\ny?y???\n?b?\nyyo\n?y?g?\ny??b??\nr?r\n??o???r?\n??\n???g??\ny?b??\n????y\n??r???yy\nv?r?go?\n?oy?b??y\n??\n?v??g?\n????r\nbo?gb?b?\n?byr????\n??b??\n????r???\nv??g?oy\n??y?v\n??\no???g?b\n???\nr??r?y\n?bog\n?g?????\nr?y?????\no?\n??v\no?o????g\nb????\n?v?g\n?y?v?\n??r??b?\nbyo??\nb?b???\n?gy??\nv??gv??v\n??r?b\ng??\n?r?r\nv?r?rb\n??\n??y?o\n?r??\n?g??y\n?gb\n????b\n?r???\n????????\nbrv??\nby?\n?yb???\ngy????\n??or\nv?\ny??\n???r?y\n?????v?b\no?g\no??b?\n?r?yb??\ng??y\nvyb??\n?oo??\n?????b??\nv?????o?\nyb??b??\n?v????og\n??????\n?y?g????\n?????\n?y?g?r??\nbv\ng?b?r\n?y??????\nog\nrgo\n????\n???b?\n?o\ng?rbg?o?\n????g??\n?gv?o?b?\n??y?\n???\nr??\nr????\ny??\n?v???\n?gb?b\n?v?v?\n??????\n??v\noo???\n?g????\n???g???\n???r\n??r?\ngyrrb??v\n???vg?\novgo???\n??g\n???y\n??b?\n?vyb???\ny?\n?bv???o?\n?o???by?\n???????g\n??v\ngbb\n?b???\n??o???g?\n????b???\n?g\n????\n????\n????rr?\ny?????y\ngvr????y\n??rby\n??o??g??\n??\ny???????\n????\n?vg?y?\n???\nv?y??g\nr??r????\n?rg?\n?b????\nv????vy\n?????o\nr???o\n??\no?b??v?\n??o?r\n?gb????\ngvv??o?\n??g??v??\nbr??y\n?bvr??b\n?g?y\nrr\n?o?r???y\n???gg??r\n?gr??g\nr????g\n??v?yb\nrr?\nrv?\n?v?gg???\n??\n?????vv\ny?\nrr?\n???';
var $author$project$Main$sample1 = 'rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???';
var $author$project$Main$sample2 = 'rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r';
var $author$project$Main$initModel = F2(
	function (oneBarcode, dataSource) {
		var debug = '_';
		var data = function () {
			switch (dataSource) {
				case 1:
					return $author$project$Main$sample1;
				case 2:
					return $author$project$Main$sample2;
				default:
					return $author$project$Main$input;
			}
		}();
		var lines = A2($elm$core$String$split, '\n', data);
		var unmatched = oneBarcode ? _List_fromArray(
			[
				$elm$core$String$concat(lines)
			]) : lines;
		var model = {_: lines, ab: 0, l: $elm$core$Maybe$Nothing, r: dataSource, x: debug, P: false, z: _List_Nil, G: oneBarcode, B: true, Y: $author$project$Main$defaultTickInterval, D: unmatched};
		return model;
	});
var $elm$core$Platform$Cmd$batch = _Platform_batch;
var $elm$core$Platform$Cmd$none = $elm$core$Platform$Cmd$batch(_List_Nil);
var $author$project$Main$init = function (_v0) {
	return _Utils_Tuple2(
		A2($author$project$Main$initModel, false, 0),
		$elm$core$Platform$Cmd$none);
};
var $author$project$Main$Tick = {$: 0};
var $elm$time$Time$Every = F2(
	function (a, b) {
		return {$: 0, a: a, b: b};
	});
var $elm$time$Time$State = F2(
	function (taggers, processes) {
		return {ap: processes, aw: taggers};
	});
var $elm$core$Dict$RBEmpty_elm_builtin = {$: -2};
var $elm$core$Dict$empty = $elm$core$Dict$RBEmpty_elm_builtin;
var $elm$time$Time$init = $elm$core$Task$succeed(
	A2($elm$time$Time$State, $elm$core$Dict$empty, $elm$core$Dict$empty));
var $elm$core$Basics$compare = _Utils_compare;
var $elm$core$Dict$get = F2(
	function (targetKey, dict) {
		get:
		while (true) {
			if (dict.$ === -2) {
				return $elm$core$Maybe$Nothing;
			} else {
				var key = dict.b;
				var value = dict.c;
				var left = dict.d;
				var right = dict.e;
				var _v1 = A2($elm$core$Basics$compare, targetKey, key);
				switch (_v1) {
					case 0:
						var $temp$targetKey = targetKey,
							$temp$dict = left;
						targetKey = $temp$targetKey;
						dict = $temp$dict;
						continue get;
					case 1:
						return $elm$core$Maybe$Just(value);
					default:
						var $temp$targetKey = targetKey,
							$temp$dict = right;
						targetKey = $temp$targetKey;
						dict = $temp$dict;
						continue get;
				}
			}
		}
	});
var $elm$core$Dict$Black = 1;
var $elm$core$Dict$RBNode_elm_builtin = F5(
	function (a, b, c, d, e) {
		return {$: -1, a: a, b: b, c: c, d: d, e: e};
	});
var $elm$core$Dict$Red = 0;
var $elm$core$Dict$balance = F5(
	function (color, key, value, left, right) {
		if ((right.$ === -1) && (!right.a)) {
			var _v1 = right.a;
			var rK = right.b;
			var rV = right.c;
			var rLeft = right.d;
			var rRight = right.e;
			if ((left.$ === -1) && (!left.a)) {
				var _v3 = left.a;
				var lK = left.b;
				var lV = left.c;
				var lLeft = left.d;
				var lRight = left.e;
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					0,
					key,
					value,
					A5($elm$core$Dict$RBNode_elm_builtin, 1, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, 1, rK, rV, rLeft, rRight));
			} else {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					color,
					rK,
					rV,
					A5($elm$core$Dict$RBNode_elm_builtin, 0, key, value, left, rLeft),
					rRight);
			}
		} else {
			if ((((left.$ === -1) && (!left.a)) && (left.d.$ === -1)) && (!left.d.a)) {
				var _v5 = left.a;
				var lK = left.b;
				var lV = left.c;
				var _v6 = left.d;
				var _v7 = _v6.a;
				var llK = _v6.b;
				var llV = _v6.c;
				var llLeft = _v6.d;
				var llRight = _v6.e;
				var lRight = left.e;
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					0,
					lK,
					lV,
					A5($elm$core$Dict$RBNode_elm_builtin, 1, llK, llV, llLeft, llRight),
					A5($elm$core$Dict$RBNode_elm_builtin, 1, key, value, lRight, right));
			} else {
				return A5($elm$core$Dict$RBNode_elm_builtin, color, key, value, left, right);
			}
		}
	});
var $elm$core$Dict$insertHelp = F3(
	function (key, value, dict) {
		if (dict.$ === -2) {
			return A5($elm$core$Dict$RBNode_elm_builtin, 0, key, value, $elm$core$Dict$RBEmpty_elm_builtin, $elm$core$Dict$RBEmpty_elm_builtin);
		} else {
			var nColor = dict.a;
			var nKey = dict.b;
			var nValue = dict.c;
			var nLeft = dict.d;
			var nRight = dict.e;
			var _v1 = A2($elm$core$Basics$compare, key, nKey);
			switch (_v1) {
				case 0:
					return A5(
						$elm$core$Dict$balance,
						nColor,
						nKey,
						nValue,
						A3($elm$core$Dict$insertHelp, key, value, nLeft),
						nRight);
				case 1:
					return A5($elm$core$Dict$RBNode_elm_builtin, nColor, nKey, value, nLeft, nRight);
				default:
					return A5(
						$elm$core$Dict$balance,
						nColor,
						nKey,
						nValue,
						nLeft,
						A3($elm$core$Dict$insertHelp, key, value, nRight));
			}
		}
	});
var $elm$core$Dict$insert = F3(
	function (key, value, dict) {
		var _v0 = A3($elm$core$Dict$insertHelp, key, value, dict);
		if ((_v0.$ === -1) && (!_v0.a)) {
			var _v1 = _v0.a;
			var k = _v0.b;
			var v = _v0.c;
			var l = _v0.d;
			var r = _v0.e;
			return A5($elm$core$Dict$RBNode_elm_builtin, 1, k, v, l, r);
		} else {
			var x = _v0;
			return x;
		}
	});
var $elm$time$Time$addMySub = F2(
	function (_v0, state) {
		var interval = _v0.a;
		var tagger = _v0.b;
		var _v1 = A2($elm$core$Dict$get, interval, state);
		if (_v1.$ === 1) {
			return A3(
				$elm$core$Dict$insert,
				interval,
				_List_fromArray(
					[tagger]),
				state);
		} else {
			var taggers = _v1.a;
			return A3(
				$elm$core$Dict$insert,
				interval,
				A2($elm$core$List$cons, tagger, taggers),
				state);
		}
	});
var $elm$core$Process$kill = _Scheduler_kill;
var $elm$core$Dict$foldl = F3(
	function (func, acc, dict) {
		foldl:
		while (true) {
			if (dict.$ === -2) {
				return acc;
			} else {
				var key = dict.b;
				var value = dict.c;
				var left = dict.d;
				var right = dict.e;
				var $temp$func = func,
					$temp$acc = A3(
					func,
					key,
					value,
					A3($elm$core$Dict$foldl, func, acc, left)),
					$temp$dict = right;
				func = $temp$func;
				acc = $temp$acc;
				dict = $temp$dict;
				continue foldl;
			}
		}
	});
var $elm$core$Dict$merge = F6(
	function (leftStep, bothStep, rightStep, leftDict, rightDict, initialResult) {
		var stepState = F3(
			function (rKey, rValue, _v0) {
				stepState:
				while (true) {
					var list = _v0.a;
					var result = _v0.b;
					if (!list.b) {
						return _Utils_Tuple2(
							list,
							A3(rightStep, rKey, rValue, result));
					} else {
						var _v2 = list.a;
						var lKey = _v2.a;
						var lValue = _v2.b;
						var rest = list.b;
						if (_Utils_cmp(lKey, rKey) < 0) {
							var $temp$rKey = rKey,
								$temp$rValue = rValue,
								$temp$_v0 = _Utils_Tuple2(
								rest,
								A3(leftStep, lKey, lValue, result));
							rKey = $temp$rKey;
							rValue = $temp$rValue;
							_v0 = $temp$_v0;
							continue stepState;
						} else {
							if (_Utils_cmp(lKey, rKey) > 0) {
								return _Utils_Tuple2(
									list,
									A3(rightStep, rKey, rValue, result));
							} else {
								return _Utils_Tuple2(
									rest,
									A4(bothStep, lKey, lValue, rValue, result));
							}
						}
					}
				}
			});
		var _v3 = A3(
			$elm$core$Dict$foldl,
			stepState,
			_Utils_Tuple2(
				$elm$core$Dict$toList(leftDict),
				initialResult),
			rightDict);
		var leftovers = _v3.a;
		var intermediateResult = _v3.b;
		return A3(
			$elm$core$List$foldl,
			F2(
				function (_v4, result) {
					var k = _v4.a;
					var v = _v4.b;
					return A3(leftStep, k, v, result);
				}),
			intermediateResult,
			leftovers);
	});
var $elm$core$Platform$sendToSelf = _Platform_sendToSelf;
var $elm$time$Time$Name = function (a) {
	return {$: 0, a: a};
};
var $elm$time$Time$Offset = function (a) {
	return {$: 1, a: a};
};
var $elm$time$Time$Zone = F2(
	function (a, b) {
		return {$: 0, a: a, b: b};
	});
var $elm$time$Time$customZone = $elm$time$Time$Zone;
var $elm$time$Time$setInterval = _Time_setInterval;
var $elm$core$Process$spawn = _Scheduler_spawn;
var $elm$time$Time$spawnHelp = F3(
	function (router, intervals, processes) {
		if (!intervals.b) {
			return $elm$core$Task$succeed(processes);
		} else {
			var interval = intervals.a;
			var rest = intervals.b;
			var spawnTimer = $elm$core$Process$spawn(
				A2(
					$elm$time$Time$setInterval,
					interval,
					A2($elm$core$Platform$sendToSelf, router, interval)));
			var spawnRest = function (id) {
				return A3(
					$elm$time$Time$spawnHelp,
					router,
					rest,
					A3($elm$core$Dict$insert, interval, id, processes));
			};
			return A2($elm$core$Task$andThen, spawnRest, spawnTimer);
		}
	});
var $elm$time$Time$onEffects = F3(
	function (router, subs, _v0) {
		var processes = _v0.ap;
		var rightStep = F3(
			function (_v6, id, _v7) {
				var spawns = _v7.a;
				var existing = _v7.b;
				var kills = _v7.c;
				return _Utils_Tuple3(
					spawns,
					existing,
					A2(
						$elm$core$Task$andThen,
						function (_v5) {
							return kills;
						},
						$elm$core$Process$kill(id)));
			});
		var newTaggers = A3($elm$core$List$foldl, $elm$time$Time$addMySub, $elm$core$Dict$empty, subs);
		var leftStep = F3(
			function (interval, taggers, _v4) {
				var spawns = _v4.a;
				var existing = _v4.b;
				var kills = _v4.c;
				return _Utils_Tuple3(
					A2($elm$core$List$cons, interval, spawns),
					existing,
					kills);
			});
		var bothStep = F4(
			function (interval, taggers, id, _v3) {
				var spawns = _v3.a;
				var existing = _v3.b;
				var kills = _v3.c;
				return _Utils_Tuple3(
					spawns,
					A3($elm$core$Dict$insert, interval, id, existing),
					kills);
			});
		var _v1 = A6(
			$elm$core$Dict$merge,
			leftStep,
			bothStep,
			rightStep,
			newTaggers,
			processes,
			_Utils_Tuple3(
				_List_Nil,
				$elm$core$Dict$empty,
				$elm$core$Task$succeed(0)));
		var spawnList = _v1.a;
		var existingDict = _v1.b;
		var killTask = _v1.c;
		return A2(
			$elm$core$Task$andThen,
			function (newProcesses) {
				return $elm$core$Task$succeed(
					A2($elm$time$Time$State, newTaggers, newProcesses));
			},
			A2(
				$elm$core$Task$andThen,
				function (_v2) {
					return A3($elm$time$Time$spawnHelp, router, spawnList, existingDict);
				},
				killTask));
	});
var $elm$time$Time$Posix = $elm$core$Basics$identity;
var $elm$time$Time$millisToPosix = $elm$core$Basics$identity;
var $elm$time$Time$now = _Time_now($elm$time$Time$millisToPosix);
var $elm$time$Time$onSelfMsg = F3(
	function (router, interval, state) {
		var _v0 = A2($elm$core$Dict$get, interval, state.aw);
		if (_v0.$ === 1) {
			return $elm$core$Task$succeed(state);
		} else {
			var taggers = _v0.a;
			var tellTaggers = function (time) {
				return $elm$core$Task$sequence(
					A2(
						$elm$core$List$map,
						function (tagger) {
							return A2(
								$elm$core$Platform$sendToApp,
								router,
								tagger(time));
						},
						taggers));
			};
			return A2(
				$elm$core$Task$andThen,
				function (_v1) {
					return $elm$core$Task$succeed(state);
				},
				A2($elm$core$Task$andThen, tellTaggers, $elm$time$Time$now));
		}
	});
var $elm$core$Basics$composeL = F3(
	function (g, f, x) {
		return g(
			f(x));
	});
var $elm$time$Time$subMap = F2(
	function (f, _v0) {
		var interval = _v0.a;
		var tagger = _v0.b;
		return A2(
			$elm$time$Time$Every,
			interval,
			A2($elm$core$Basics$composeL, f, tagger));
	});
_Platform_effectManagers['Time'] = _Platform_createManager($elm$time$Time$init, $elm$time$Time$onEffects, $elm$time$Time$onSelfMsg, 0, $elm$time$Time$subMap);
var $elm$time$Time$subscription = _Platform_leaf('Time');
var $elm$time$Time$every = F2(
	function (interval, tagger) {
		return $elm$time$Time$subscription(
			A2($elm$time$Time$Every, interval, tagger));
	});
var $elm$core$Platform$Sub$batch = _Platform_batch;
var $elm$core$Platform$Sub$none = $elm$core$Platform$Sub$batch(_List_Nil);
var $author$project$Main$subscriptions = function (model) {
	return (model.P || model.B) ? $elm$core$Platform$Sub$none : A2(
		$elm$time$Time$every,
		model.Y,
		function (_v0) {
			return $author$project$Main$Tick;
		});
};
var $author$project$Main$updateClear = function (model) {
	return A2($author$project$Main$initModel, model.G, model.r);
};
var $elm$core$Bitwise$and = _Bitwise_and;
var $elm$core$Bitwise$shiftRightBy = _Bitwise_shiftRightBy;
var $elm$core$String$repeatHelp = F3(
	function (n, chunk, result) {
		return (n <= 0) ? result : A3(
			$elm$core$String$repeatHelp,
			n >> 1,
			_Utils_ap(chunk, chunk),
			(!(n & 1)) ? result : _Utils_ap(result, chunk));
	});
var $elm$core$String$repeat = F2(
	function (n, chunk) {
		return A3($elm$core$String$repeatHelp, n, chunk, '');
	});
var $elm$core$Maybe$map = F2(
	function (f, maybe) {
		if (!maybe.$) {
			var value = maybe.a;
			return $elm$core$Maybe$Just(
				f(value));
		} else {
			return $elm$core$Maybe$Nothing;
		}
	});
var $author$project$Main$getCharMaybe = F2(
	function (index, str) {
		return (index < 0) ? $elm$core$Maybe$Nothing : A2(
			$elm$core$Maybe$map,
			$elm$core$Tuple$first,
			$elm$core$String$uncons(
				A2($elm$core$String$dropLeft, index, str)));
	});
var $elm$core$Maybe$withDefault = F2(
	function (_default, maybe) {
		if (!maybe.$) {
			var value = maybe.a;
			return value;
		} else {
			return _default;
		}
	});
var $author$project$Main$getChar = F2(
	function (index, str) {
		return A2(
			$elm$core$Maybe$withDefault,
			'?',
			A2($author$project$Main$getCharMaybe, index, str));
	});
var $elm$core$String$fromList = _String_fromList;
var $author$project$Main$tryMergePairsLoop = F2(
	function (acc, pairs) {
		tryMergePairsLoop:
		while (true) {
			if (!pairs.b) {
				return $elm$core$Maybe$Just(
					$elm$core$String$fromList(
						$elm$core$List$reverse(acc)));
			} else {
				var _v1 = pairs.a;
				var a = _v1.a;
				var b = _v1.b;
				var rest = pairs.b;
				if (_Utils_eq(a, b)) {
					var $temp$acc = A2($elm$core$List$cons, a, acc),
						$temp$pairs = rest;
					acc = $temp$acc;
					pairs = $temp$pairs;
					continue tryMergePairsLoop;
				} else {
					if (a === '?') {
						var $temp$acc = A2($elm$core$List$cons, b, acc),
							$temp$pairs = rest;
						acc = $temp$acc;
						pairs = $temp$pairs;
						continue tryMergePairsLoop;
					} else {
						if (b === '?') {
							var $temp$acc = A2($elm$core$List$cons, a, acc),
								$temp$pairs = rest;
							acc = $temp$acc;
							pairs = $temp$pairs;
							continue tryMergePairsLoop;
						} else {
							return $elm$core$Maybe$Nothing;
						}
					}
				}
			}
		}
	});
var $author$project$Main$tryMerge = F2(
	function (p, s) {
		var indexes = A2(
			$elm$core$List$range,
			0,
			$elm$core$String$length(p) - 1);
		var pairs = A2(
			$elm$core$List$map,
			function (i) {
				return _Utils_Tuple2(
					A2($author$project$Main$getChar, i, p),
					A2($author$project$Main$getChar, i, s));
			},
			indexes);
		return A2($author$project$Main$tryMergePairsLoop, _List_Nil, pairs);
	});
var $author$project$Main$updateStep = function (model) {
	var _v0 = model.l;
	if (!_v0.$) {
		var cur = _v0.a;
		var u = cur.v;
		var p = cur.q;
		var m = cur.s;
		var len = $elm$core$String$length(p);
		var next = A2($elm$core$String$left, len, u);
		var rest = A2($elm$core$String$dropLeft, len, u);
		var _v1 = A2($author$project$Main$tryMerge, p, next);
		if (!_v1.$) {
			var updatedPattern = _v1.a;
			var unchecked = A2($elm$core$String$dropLeft, len, cur.v);
			var matches = cur.s + 1;
			var replacement = {q: updatedPattern, s: matches, n: cur.n, v: unchecked};
			if ($elm$core$String$isEmpty(unchecked)) {
				var originalLength = $elm$core$String$length(cur.n);
				var completedLine = A2(
					$elm$core$String$left,
					originalLength,
					A2($elm$core$String$repeat, matches, updatedPattern));
				var matchedLine = {
					Q: updatedPattern,
					R: A2($elm$core$String$dropLeft, len, completedLine)
				};
				var matchedLines = _Utils_ap(
					model.z,
					_List_fromArray(
						[matchedLine]));
				return _Utils_update(
					model,
					{l: $elm$core$Maybe$Nothing, x: updatedPattern, z: matchedLines});
			} else {
				return _Utils_update(
					model,
					{
						l: $elm$core$Maybe$Just(replacement),
						x: updatedPattern
					});
			}
		} else {
			var nextCandidate = A2($elm$core$String$left, len + 1, cur.n);
			var replacement = {
				q: nextCandidate,
				s: 1,
				n: cur.n,
				v: A2(
					$elm$core$String$dropLeft,
					$elm$core$String$length(nextCandidate),
					cur.n)
			};
			return _Utils_update(
				model,
				{
					l: $elm$core$Maybe$Just(replacement),
					x: nextCandidate
				});
		}
	} else {
		var _v2 = model.D;
		if (!_v2.b) {
			return _Utils_update(
				model,
				{x: '_', P: true, B: true});
		} else {
			var line = _v2.a;
			var rest = _v2.b;
			var r = A2($elm$core$String$dropLeft, 1, line);
			var p = A2($elm$core$String$left, 1, line);
			var cur = {
				q: p,
				s: 1,
				n: line,
				v: A2(
					$elm$core$String$dropLeft,
					$elm$core$String$length(p),
					line)
			};
			return _Utils_update(
				model,
				{
					l: $elm$core$Maybe$Just(cur),
					x: p,
					D: rest
				});
		}
	}
};
var $elm$core$Basics$not = _Basics_not;
var $author$project$Main$updateToggleOneBarcode = function (model) {
	var oneBarcode = !model.G;
	return A2($author$project$Main$initModel, oneBarcode, model.r);
};
var $author$project$Main$updateTogglePlay = function (model) {
	var paused = !model.B;
	return _Utils_update(
		model,
		{B: paused});
};
var $author$project$Main$updateUseDataSource = F2(
	function (dataSource, model) {
		return A2($author$project$Main$initModel, model.G, dataSource);
	});
var $author$project$Main$update = F2(
	function (msg, model) {
		switch (msg.$) {
			case 2:
				return _Utils_Tuple2(
					$author$project$Main$updateClear(model),
					$elm$core$Platform$Cmd$none);
			case 3:
				return _Utils_Tuple2(
					$author$project$Main$updateTogglePlay(model),
					$elm$core$Platform$Cmd$none);
			case 4:
				return _Utils_Tuple2(
					$author$project$Main$updateToggleOneBarcode(model),
					$elm$core$Platform$Cmd$none);
			case 5:
				var dataSource = msg.a;
				return _Utils_Tuple2(
					A2($author$project$Main$updateUseDataSource, dataSource, model),
					$elm$core$Platform$Cmd$none);
			case 0:
				return _Utils_Tuple2(
					$author$project$Main$updateStep(model),
					$elm$core$Platform$Cmd$none);
			default:
				return _Utils_Tuple2(
					$author$project$Main$updateStep(model),
					$elm$core$Platform$Cmd$none);
		}
	});
var $author$project$Main$Clear = {$: 2};
var $author$project$Main$Sample1 = 1;
var $author$project$Main$Sample2 = 2;
var $author$project$Main$Step = {$: 1};
var $author$project$Main$ToggleOneBarcode = {$: 4};
var $author$project$Main$TogglePlay = {$: 3};
var $author$project$Main$UseDataSource = function (a) {
	return {$: 5, a: a};
};
var $elm$html$Html$a = _VirtualDom_node('a');
var $elm$json$Json$Encode$string = _Json_wrap;
var $elm$html$Html$Attributes$stringProperty = F2(
	function (key, string) {
		return A2(
			_VirtualDom_property,
			key,
			$elm$json$Json$Encode$string(string));
	});
var $elm$html$Html$Attributes$align = $elm$html$Html$Attributes$stringProperty('align');
var $elm$html$Html$button = _VirtualDom_node('button');
var $elm$json$Json$Encode$bool = _Json_wrap;
var $elm$html$Html$Attributes$boolProperty = F2(
	function (key, bool) {
		return A2(
			_VirtualDom_property,
			key,
			$elm$json$Json$Encode$bool(bool));
	});
var $elm$html$Html$Attributes$checked = $elm$html$Html$Attributes$boolProperty('checked');
var $elm$core$List$append = F2(
	function (xs, ys) {
		if (!ys.b) {
			return xs;
		} else {
			return A3($elm$core$List$foldr, $elm$core$List$cons, ys, xs);
		}
	});
var $elm$core$List$concat = function (lists) {
	return A3($elm$core$List$foldr, $elm$core$List$append, _List_Nil, lists);
};
var $elm$core$List$concatMap = F2(
	function (f, list) {
		return $elm$core$List$concat(
			A2($elm$core$List$map, f, list));
	});
var $elm$html$Html$div = _VirtualDom_node('div');
var $elm$html$Html$Attributes$href = function (url) {
	return A2(
		$elm$html$Html$Attributes$stringProperty,
		'href',
		_VirtualDom_noJavaScriptUri(url));
};
var $elm$html$Html$input = _VirtualDom_node('input');
var $elm$html$Html$label = _VirtualDom_node('label');
var $elm$virtual_dom$VirtualDom$Normal = function (a) {
	return {$: 0, a: a};
};
var $elm$virtual_dom$VirtualDom$on = _VirtualDom_on;
var $elm$html$Html$Events$on = F2(
	function (event, decoder) {
		return A2(
			$elm$virtual_dom$VirtualDom$on,
			event,
			$elm$virtual_dom$VirtualDom$Normal(decoder));
	});
var $elm$html$Html$Events$onClick = function (msg) {
	return A2(
		$elm$html$Html$Events$on,
		'click',
		$elm$json$Json$Decode$succeed(msg));
};
var $elm$virtual_dom$VirtualDom$style = _VirtualDom_style;
var $elm$html$Html$Attributes$style = $elm$virtual_dom$VirtualDom$style;
var $elm$core$List$sum = function (numbers) {
	return A3($elm$core$List$foldl, $elm$core$Basics$add, 0, numbers);
};
var $elm$html$Html$table = _VirtualDom_node('table');
var $elm$html$Html$td = _VirtualDom_node('td');
var $elm$virtual_dom$VirtualDom$text = _VirtualDom_text;
var $elm$html$Html$text = $elm$virtual_dom$VirtualDom$text;
var $elm$html$Html$br = _VirtualDom_node('br');
var $elm$core$List$head = function (list) {
	if (list.b) {
		var x = list.a;
		var xs = list.b;
		return $elm$core$Maybe$Just(x);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $elm$core$List$intersperse = F2(
	function (sep, xs) {
		if (!xs.b) {
			return _List_Nil;
		} else {
			var hd = xs.a;
			var tl = xs.b;
			var step = F2(
				function (x, rest) {
					return A2(
						$elm$core$List$cons,
						sep,
						A2($elm$core$List$cons, x, rest));
				});
			var spersed = A3($elm$core$List$foldr, step, _List_Nil, tl);
			return A2($elm$core$List$cons, hd, spersed);
		}
	});
var $elm$core$List$isEmpty = function (xs) {
	if (!xs.b) {
		return true;
	} else {
		return false;
	}
};
var $elm$html$Html$Attributes$class = $elm$html$Html$Attributes$stringProperty('className');
var $elm$html$Html$span = _VirtualDom_node('span');
var $author$project$Main$toBoldSpanElement = F2(
	function (cssClassName, str) {
		return A2(
			$elm$html$Html$span,
			_List_fromArray(
				[
					$elm$html$Html$Attributes$class(cssClassName),
					A2($elm$html$Html$Attributes$style, 'font-weight', 'bold')
				]),
			_List_fromArray(
				[
					$elm$html$Html$text(str)
				]));
	});
var $author$project$Main$toReverseChunksLoop = F3(
	function (acc, size, str) {
		toReverseChunksLoop:
		while (true) {
			if ($elm$core$String$isEmpty(str)) {
				return acc;
			} else {
				var rest = A2($elm$core$String$dropLeft, size, str);
				var chunk = A2($elm$core$String$left, size, str);
				var $temp$acc = A2($elm$core$List$cons, chunk, acc),
					$temp$size = size,
					$temp$str = rest;
				acc = $temp$acc;
				size = $temp$size;
				str = $temp$str;
				continue toReverseChunksLoop;
			}
		}
	});
var $author$project$Main$toReverseChunks = F2(
	function (size, str) {
		return (size > 0) ? A3($author$project$Main$toReverseChunksLoop, _List_Nil, size, str) : _List_Nil;
	});
var $author$project$Main$toSpanElement = F2(
	function (cssClassName, str) {
		return A2(
			$elm$html$Html$span,
			_List_fromArray(
				[
					$elm$html$Html$Attributes$class(cssClassName)
				]),
			_List_fromArray(
				[
					$elm$html$Html$text(str)
				]));
	});
var $author$project$Main$toCurrentHtmlElement = function (line) {
	var uncheckedStr = (!line.s) ? A2(
		$elm$core$String$dropLeft,
		$elm$core$String$length(line.q),
		line.v) : line.v;
	var matchedStr = A2($elm$core$String$repeat, line.s - 1, line.q);
	var lastBreakList = _List_fromArray(
		[
			A2($elm$html$Html$br, _List_Nil, _List_Nil)
		]);
	var chunkSize = 80;
	var reversePatternChunks = A2($author$project$Main$toReverseChunks, chunkSize, line.q);
	var lastPatternChunkLength = $elm$core$String$length(
		A2(
			$elm$core$Maybe$withDefault,
			'?',
			$elm$core$List$head(reversePatternChunks)));
	var firstMatchedChunkLength = chunkSize - lastPatternChunkLength;
	var firstMatchedChunk = A2($elm$core$String$left, firstMatchedChunkLength, matchedStr);
	var remainingMatched = A2($elm$core$String$dropLeft, firstMatchedChunkLength, matchedStr);
	var reverseMatchedChunks = A2($author$project$Main$toReverseChunks, chunkSize, remainingMatched);
	var matchedChunks = A2(
		$elm$core$List$cons,
		firstMatchedChunk,
		$elm$core$List$reverse(reverseMatchedChunks));
	var matchedElementList = A2(
		$elm$core$List$intersperse,
		A2($elm$html$Html$br, _List_Nil, _List_Nil),
		A2(
			$elm$core$List$map,
			$author$project$Main$toSpanElement('mark-undefined adaptive'),
			matchedChunks));
	var usedLineSpace = $elm$core$List$isEmpty(reverseMatchedChunks) ? (lastPatternChunkLength + $elm$core$String$length(firstMatchedChunk)) : $elm$core$String$length(
		A2(
			$elm$core$Maybe$withDefault,
			'?',
			$elm$core$List$head(reverseMatchedChunks)));
	var freeLineSpace = chunkSize - usedLineSpace;
	var firstUncheckedChunk = A2($elm$core$String$left, freeLineSpace, uncheckedStr);
	var remainingUnchecked = A2($elm$core$String$dropLeft, freeLineSpace, uncheckedStr);
	var patternChunks = $elm$core$List$reverse(reversePatternChunks);
	var patternElementList = A2(
		$elm$core$List$intersperse,
		A2($elm$html$Html$br, _List_Nil, _List_Nil),
		A2(
			$elm$core$List$map,
			$author$project$Main$toBoldSpanElement('mark-undefined adaptive'),
			patternChunks));
	var reverseUncheckedChunks = A2($author$project$Main$toReverseChunks, chunkSize, remainingUnchecked);
	var uncheckedChunks = A2(
		$elm$core$List$cons,
		firstUncheckedChunk,
		$elm$core$List$reverse(reverseUncheckedChunks));
	var uncheckedElementList = A2(
		$elm$core$List$intersperse,
		A2($elm$html$Html$br, _List_Nil, _List_Nil),
		A2($elm$core$List$map, $elm$html$Html$text, uncheckedChunks));
	return $elm$core$List$concat(
		_List_fromArray(
			[patternElementList, matchedElementList, uncheckedElementList, lastBreakList]));
};
var $author$project$Main$toMatchedHtmlElement = function (line) {
	var lastBreakList = _List_fromArray(
		[
			A2($elm$html$Html$br, _List_Nil, _List_Nil)
		]);
	var chunkSize = 80;
	var reversePatternChunks = A2($author$project$Main$toReverseChunks, chunkSize, line.Q);
	var lastPatternChunk = A2(
		$elm$core$Maybe$withDefault,
		'?',
		$elm$core$List$head(reversePatternChunks));
	var lastPatternChunkLength = $elm$core$String$length(lastPatternChunk);
	var firstMarkedChunkLength = chunkSize - lastPatternChunkLength;
	var firstMarkedChunk = A2($elm$core$String$left, firstMarkedChunkLength, line.R);
	var remainingRest = A2($elm$core$String$dropLeft, firstMarkedChunkLength, line.R);
	var reverseMarkedChunks = A2($author$project$Main$toReverseChunks, chunkSize, remainingRest);
	var markedChunks = A2(
		$elm$core$List$cons,
		firstMarkedChunk,
		$elm$core$List$reverse(reverseMarkedChunks));
	var markedElementList = A2(
		$elm$core$List$intersperse,
		A2($elm$html$Html$br, _List_Nil, _List_Nil),
		A2(
			$elm$core$List$map,
			$author$project$Main$toSpanElement('mark-ok adaptive'),
			markedChunks));
	var patternChunks = $elm$core$List$reverse(reversePatternChunks);
	var patternElementList = A2(
		$elm$core$List$intersperse,
		A2($elm$html$Html$br, _List_Nil, _List_Nil),
		A2(
			$elm$core$List$map,
			$author$project$Main$toBoldSpanElement('mark-ok adaptive'),
			patternChunks));
	return $elm$core$List$concat(
		_List_fromArray(
			[patternElementList, markedElementList, lastBreakList]));
};
var $author$project$Main$toUncheckedHtmlElement = function (s) {
	var lastBreakList = _List_fromArray(
		[
			A2($elm$html$Html$br, _List_Nil, _List_Nil)
		]);
	var chunkSize = 80;
	var chunks = $elm$core$List$reverse(
		A2($author$project$Main$toReverseChunks, chunkSize, s));
	var elementList = A2(
		$elm$core$List$intersperse,
		A2($elm$html$Html$br, _List_Nil, _List_Nil),
		A2($elm$core$List$map, $elm$html$Html$text, chunks));
	return $elm$core$List$concat(
		_List_fromArray(
			[elementList, lastBreakList]));
};
var $elm$html$Html$tr = _VirtualDom_node('tr');
var $elm$html$Html$Attributes$type_ = $elm$html$Html$Attributes$stringProperty('type');
var $author$project$Main$view = function (model) {
	var unmatchedElements = A2($elm$core$List$concatMap, $author$project$Main$toUncheckedHtmlElement, model.D);
	var unmatchedCount = $elm$core$List$length(model.D);
	var textFontSize = function () {
		var _v2 = model.r;
		switch (_v2) {
			case 1:
				return '16px';
			case 2:
				return '16px';
			default:
				return '16px';
		}
	}();
	var matchedElements = A2($elm$core$List$concatMap, $author$project$Main$toMatchedHtmlElement, model.z);
	var matchedCount = $elm$core$List$length(model.z);
	var debugStr = '# unmatched lines: ' + $elm$core$String$fromInt(
		$elm$core$List$length(model.D));
	var currentElements = function () {
		var _v1 = model.l;
		if (!_v1.$) {
			var cur = _v1.a;
			return $author$project$Main$toCurrentHtmlElement(cur);
		} else {
			return _List_Nil;
		}
	}();
	var elements = $elm$core$List$concat(
		_List_fromArray(
			[matchedElements, currentElements, unmatchedElements]));
	var currentCount = function () {
		var _v0 = model.l;
		if (_v0.$ === 1) {
			return 0;
		} else {
			return 1;
		}
	}();
	var totalLines = (matchedCount + currentCount) + unmatchedCount;
	var progress = ((100 * matchedCount) / totalLines) | 0;
	var commandsStr = '';
	var answer = $elm$core$List$sum(
		A2(
			$elm$core$List$map,
			function (line) {
				return $elm$core$String$length(line.Q);
			},
			model.z));
	return A2(
		$elm$html$Html$table,
		_List_fromArray(
			[
				$elm$html$Html$Attributes$align('center'),
				A2($elm$html$Html$Attributes$style, 'width', '100%'),
				A2($elm$html$Html$Attributes$style, 'font-family', 'Courier New')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$tr,
				_List_Nil,
				_List_fromArray(
					[
						A2(
						$elm$html$Html$td,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$align('center'),
								A2($elm$html$Html$Attributes$style, 'font-family', 'Courier New'),
								A2($elm$html$Html$Attributes$style, 'font-size', '32px'),
								A2($elm$html$Html$Attributes$style, 'padding', '10px')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$div,
								_List_Nil,
								_List_fromArray(
									[
										$elm$html$Html$text('Advent of Code 2026')
									])),
								A2(
								$elm$html$Html$div,
								_List_Nil,
								_List_fromArray(
									[
										$elm$html$Html$text('Day 4: Perilous Pier')
									]))
							]))
					])),
				A2(
				$elm$html$Html$tr,
				_List_Nil,
				_List_fromArray(
					[
						A2(
						$elm$html$Html$td,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$align('center'),
								A2($elm$html$Html$Attributes$style, 'padding-bottom', '10px')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$a,
								_List_fromArray(
									[
										$elm$html$Html$Attributes$href('https://adventofcode.com/2026/day/4')
									]),
								_List_fromArray(
									[
										$elm$html$Html$text('https://adventofcode.com/2026/day/4')
									]))
							]))
					])),
				A2(
				$elm$html$Html$tr,
				_List_Nil,
				_List_fromArray(
					[
						A2(
						$elm$html$Html$td,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$align('center'),
								A2($elm$html$Html$Attributes$style, 'font-family', 'Courier New'),
								A2($elm$html$Html$Attributes$style, 'font-size', '16px')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$input,
								_List_fromArray(
									[
										$elm$html$Html$Attributes$type_('radio'),
										$elm$html$Html$Events$onClick(
										$author$project$Main$UseDataSource(0)),
										$elm$html$Html$Attributes$checked(!model.r)
									]),
								_List_Nil),
								A2(
								$elm$html$Html$label,
								_List_Nil,
								_List_fromArray(
									[
										$elm$html$Html$text('Input')
									])),
								A2(
								$elm$html$Html$input,
								_List_fromArray(
									[
										$elm$html$Html$Attributes$type_('radio'),
										$elm$html$Html$Events$onClick(
										$author$project$Main$UseDataSource(1)),
										$elm$html$Html$Attributes$checked(model.r === 1)
									]),
								_List_Nil),
								A2(
								$elm$html$Html$label,
								_List_Nil,
								_List_fromArray(
									[
										$elm$html$Html$text('Sample1')
									])),
								A2(
								$elm$html$Html$input,
								_List_fromArray(
									[
										$elm$html$Html$Attributes$type_('radio'),
										$elm$html$Html$Events$onClick(
										$author$project$Main$UseDataSource(2)),
										$elm$html$Html$Attributes$checked(model.r === 2)
									]),
								_List_Nil),
								A2(
								$elm$html$Html$label,
								_List_Nil,
								_List_fromArray(
									[
										$elm$html$Html$text('Sample2')
									]))
							]))
					])),
				A2(
				$elm$html$Html$tr,
				_List_Nil,
				_List_fromArray(
					[
						A2(
						$elm$html$Html$td,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$align('center'),
								A2($elm$html$Html$Attributes$style, 'padding', '10px')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$button,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'width', '80px'),
										$elm$html$Html$Events$onClick($author$project$Main$Clear)
									]),
								_List_fromArray(
									[
										$elm$html$Html$text('Reset')
									])),
								A2(
								$elm$html$Html$button,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'width', '80px'),
										$elm$html$Html$Events$onClick($author$project$Main$TogglePlay)
									]),
								_List_fromArray(
									[
										model.B ? $elm$html$Html$text('Play') : $elm$html$Html$text('Pause')
									])),
								A2(
								$elm$html$Html$button,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'width', '80px'),
										$elm$html$Html$Events$onClick($author$project$Main$Step)
									]),
								_List_fromArray(
									[
										$elm$html$Html$text('Step')
									]))
							]))
					])),
				A2(
				$elm$html$Html$tr,
				_List_Nil,
				_List_fromArray(
					[
						A2(
						$elm$html$Html$td,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$align('center')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$input,
								_List_fromArray(
									[
										$elm$html$Html$Attributes$type_('checkbox'),
										$elm$html$Html$Events$onClick($author$project$Main$ToggleOneBarcode),
										$elm$html$Html$Attributes$checked(model.G)
									]),
								_List_Nil),
								A2(
								$elm$html$Html$label,
								_List_Nil,
								_List_fromArray(
									[
										$elm$html$Html$text(' One barcode')
									]))
							]))
					])),
				A2(
				$elm$html$Html$tr,
				_List_Nil,
				_List_fromArray(
					[
						A2(
						$elm$html$Html$td,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$align('center'),
								A2($elm$html$Html$Attributes$style, 'font-family', 'Courier New'),
								A2($elm$html$Html$Attributes$style, 'font-size', '24px'),
								A2($elm$html$Html$Attributes$style, 'padding-top', '10px')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$div,
								_List_Nil,
								_List_fromArray(
									[
										$elm$html$Html$text(
										$elm$core$String$fromInt(progress) + '%')
									])),
								A2(
								$elm$html$Html$div,
								_List_Nil,
								_List_fromArray(
									[
										$elm$html$Html$text(
										$elm$core$String$fromInt(answer))
									]))
							]))
					])),
				A2(
				$elm$html$Html$tr,
				_List_Nil,
				_List_fromArray(
					[
						A2(
						$elm$html$Html$td,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$align('center'),
								A2($elm$html$Html$Attributes$style, 'font-family', 'Courier New'),
								A2($elm$html$Html$Attributes$style, 'font-size', textFontSize),
								A2($elm$html$Html$Attributes$style, 'padding', '10px')
							]),
						_List_fromArray(
							[
								A2(
								$elm$html$Html$div,
								_List_fromArray(
									[
										A2($elm$html$Html$Attributes$style, 'max-width', '100%')
									]),
								elements)
							]))
					]))
			]));
};
var $author$project$Main$main = $elm$browser$Browser$element(
	{aK: $author$project$Main$init, aQ: $author$project$Main$subscriptions, aS: $author$project$Main$update, aT: $author$project$Main$view});
_Platform_export({'Main':{'init':$author$project$Main$main(
	$elm$json$Json$Decode$succeed(0))(0)}});}(this));