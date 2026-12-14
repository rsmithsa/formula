# formula
A simple extensible formula language for .NET

## Syntax
- Arithmetic: + - * % / ^ ( )
- Functions: FunctionName(Parameter, Parameter, ...)
- Variables: VariableName OR [Variable Name With Spaces]
  - Ranges: VariableName|LowerExpr:UpperExpr| OR [Variable Name With Spaces]|LowerExpr:UpperExpr|
  - Indices: VariableName|IndexExpr| OR [Variable Name With Spaces]|IndexExpr|
- Wildcard references: {Pattern} - expands to every variable whose name matches the pattern
  - The pattern is passed as-is to the variable provider's `MatchNames`, so matching is defined by the provider
  - The built-in providers support `*` (zero or more characters) and `?` (exactly one character)
  - Custom `IVariableProvider` implementations can support other pattern syntaxes (e.g. regex, prefixes, tags) - any text except `}` is accepted by the parser and passed through verbatim, including leading/trailing whitespace
  - Supports indices and ranges: {Pattern}|IndexExpr| OR {Pattern}|LowerExpr:UpperExpr|
- Constants:
  - Number: 123.0
  - Boolean: true/false
  - Text: "A string"
  - Nothing: null
- Branching: IF Expr THEN Expr ELSE Expr
- Logical: = <> > < >= <= ! && ||
- Coalesce: ??

### Examples
- (1 + 2) * 3
- SQRT(16)
- MyVar * 2
- SUM({Sales*})
- AVG({Region?Revenue}|1:12|)
- SUM(FILTER(">", 100, MyVar|1:12|))

## Function Providers
- DefaultFunctionProvider - math, aggregation & descriptive statistics
- FinancialFunctionProvider - financial functions (RATE, XIRR, etc.)
- ForecastFunctionProvider - forecasting/smoothing functions
- StochasticFunctionProvider - random number functions (RAND, RANDBETWEEN)
- ArrayFunctionProvider - array valued functions (FILTER, VMULT)
- CompositeFunctionProvider - combine multiple providers

## Usage
- From C#
  - CsWrapper.InterpretFormula("Test * 2", new MapVariableProvider(new Dictionary<string, double>() { { "Test", 1 } }), DefaultFunctionProvider.Instance)
  - CsWrapper.ParseFormula("Test * 2")
- From F#
  - Formula.Parser.Parser.parseFormulaString
  - Formula.Parser.Interpreter.interpretFormula

## Upgrading to 2.0
2.0.0 contains breaking changes for custom provider and function implementations:
- Targets .NET 10 (previously .NETStandard 2.1)
- `value` has a new `ValueArray` case - pattern matches over `value` must handle it
- Function arguments are no longer flattened before being passed to `IFunctionImplementation.Execute`
  - Each argument is passed as a single `value`; ranges & wildcard references arrive as a `ValueArray`
  - Use `Helpers.flattenValues` to restore the 1.x behaviour
- `IVariableProvider`
  - `LookupRange` returns a single `value` (a `ValueArray`) instead of `value[]`
  - New `MatchNames` members are required to support wildcard references - push matching names into the supplied `IVariableNameCollector`
    - The provider decides how a pattern is interpreted; use `CsWrapper.WildcardMatch`/`WildcardMatchIgnoreCase` (or `WildcardMatcher`) for the built-in `*`/`?` behaviour, or implement your own pattern syntax
- `identifier` has a new `WildcardIdentifier` case
  - `CsWrapper.ExtractExpressionDependencies`, `ExtractExpressionDependenciesWithRanges` and `ExtractExpressionDependenciesWithPositions` are keyed by `identifier` rather than `string`
  - Use `CsWrapper.ExtractExpressionDependencies(ast, variableProvider)` to get concrete variable names with wildcards resolved

## Version History

### 2.0.0
- Array valued functions & expressions (#30)
  - New `ValueArray` value type
  - Array constant calculation/folding support
  - ArrayFunctionProvider
    - FILTER - filter values by comparison operator, e.g. FILTER(">", 0, MyVar|1:12|)
    - VMULT - multiply a set of values by a scalar
  - Array support for the 1.4.3 descriptive stats functions
- First class wildcard/pattern variable references e.g. SUM({Sales*})
  - Pattern matching is delegated to the variable provider, allowing custom pattern syntaxes
  - Index & range support on wildcard references
  - Wildcard aware dependency extraction
  - Fast, zero allocation wildcard matcher (CsWrapper.WildcardMatch / WildcardMatchIgnoreCase)
- Random number functions - StochasticFunctionProvider (#65)
  - RAND
  - RANDBETWEEN
- Performance & memory improvements
  - No/low allocation default functions (SUM etc.) using .NET 10 SIMD
  - Interpreter no longer allocates an array per evaluated node
- ExpressionVariableProvider null handling fix
- Target .NET 10
- See [Upgrading to 2.0](#upgrading-to-20) for breaking changes

### 1.4.3
- Descriptive stats functions
   - MEAN (Alias for AVG)
   - MEDIAN
   - VARIANCE
   - VARIANCEP
   - STDEV
   - STDEVP

### 1.4.2
- Fix parser for functions starting with keywords (IFNULL, etc)
- Fix comparison differences between folded & non-folded functions - all now follow F# structural equality

### 1.4.1
- ABS function

### 1.4.0
- Forecast/smoothing functions - ForecastFunctionProvider
   - SES / FORECAST
   - DES / HOLT
   - HWA / HOLTWINTERS
   - HWM / HOLTWINTERSM
- FinancialFunctionProvider null handling improvements
- ILCompiler quality improvements

### 1.3.0
- DIV and SUMPRODUCT functions

### 1.2.0
- Nothing (null) coalescing operator '??'
- IFNULL and COALESCE functions

### 1.1.1
- IL emit based compiler index lookup bug fix

### 1.1.0
- IL emit based compiler
- ExtractExpressionDependenciesWithRanges bug fix for partially resolved ranges

### 1.0.0
- Bug fix for large expressions

### 0.13.0
- Constant folder supports folding functions with constant arguments
  - Function implementations can declare they are deterministic
  - EmptyFunctionProvider created
- Implicit cast from nullables fix/improvement

### 0.12.0
- Support for 'Nothing' data type
  - Compiler & interpreter return an Option float value
  - C# wrapper returns Nullable<double>
  - Handling of Nothing values in aggregation functions
- IFunctionProvider returns typed results
- 'null' keyword added

### 0.11.0
- Parser detection of ranges used outside of function parameters
- Remove implicit use of the first range value in operations

### 0.10.1
- Bug fix for duplicate dependencies being returned from DependencyExtractor

### 0.10.0
- Syntax support for offsets/indices on variables e.g. MyVar|1|
- FIRST, LAST, MIN, MAX functions
- Added FunctionValidator to validate function calls after parsing

### 0.9.0
- Support escaped characters in string literals
- Missing dependencies reported from dependency extractor with function defined ranges

### 0.8.0
- Better parser error reporting - new ParserException
- Position information reported from parser
- Position information reported by dependency extractor

### 0.7.0
- Syntax support for ranges on variables e.g. MyVar|1:5|
- Range support for variable providers
- Range dependency information
- SUM, AVG functions

### 0.6.0
- Typing changes to allow for typed function parameters - number, boolean, text

### 0.5.1
- Target .NETStandard 2.0

### 0.5.0
- Syntax changes
  - Support for escaping identifiers between []
  - Change function parameters to use ()

### 0.4.0
- Financial functions
- Dependency extractor
- Composite IVariableProvider
- Mutable IVariableProvider
- Testing enhancements

### 0.3.0
- Expression compiler
- Branching & logical operators
- Expression based IVariableProvider
- Composite IFunctionProvider

### 0.2.0
- Extension points for functions and variables
  - IFunctionProvider
  - IVariableProvider
- Modulus function & operator
  - MOD
  - %

### 0.1.0
- Support basic arithmetic
  - Addition/Subtraction
  - Multiplication/Division
  - Exponentiation
  - Negation
- Handful of functions
  - SQRT
  - PI
  - POW
  - COUNT
- Constant valued variables
