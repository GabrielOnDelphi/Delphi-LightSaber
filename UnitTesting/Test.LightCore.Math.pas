unit Test.LightCore.Math;

{=============================================================================================================
   2026.01.30
   Unit tests for LightCore.Math
   Tests math functions: min/max, range, percent, round, median, factorial

   Requires: TESTINSIGHT compiler directive for TestInsight integration
=============================================================================================================}

interface

uses
  DUnitX.TestFramework,
  System.SysUtils,
  System.Types;

type
  [TestFixture]
  TTestLightCoreMath = class
  public
    { Min/Max Tests }
    [Test]
    procedure TestMin3_AllDifferent;

    [Test]
    procedure TestMin3_AllSame;

    [Test]
    procedure TestMin3_TwoSame;

    [Test]
    procedure TestMin3S_Floats;

    [Test]
    procedure TestFind_Max_Integer;

    [Test]
    procedure TestFind_Max_Cardinal;

    [Test]
    procedure TestFind_Max_Double;

    { Range Tests }
    [Test]
    procedure TestNotHigherThan;

    [Test]
    procedure TestNotSmallerThan_Integer;

    [Test]
    procedure TestNotSmallerThan_Real;

    [Test]
    procedure TestEnsureZero;

    [Test]
    procedure TestEnsureRange;

    { Percent Tests }
    [Test]
    procedure TestProcentNormal;

    [Test]
    procedure TestProcentRepresent_Int64;

    [Test]
    procedure TestProcentRepresent_Extended;

    { Round Tests }
    [Test]
    procedure TestRoundEx_Up;

    [Test]
    procedure TestRoundEx_Down;

    [Test]
    procedure TestRoundEx_Exact;

    [Test]
    procedure TestRoundEx_Negative;

    [Test]
    procedure TestRoundUp;

    [Test]
    procedure TestRoundUp_Negative;

    [Test]
    procedure TestRoundDown;

    [Test]
    procedure TestRoundDown_Negative;

    [Test]
    procedure TestRoundTo_Category5;

    [Test]
    procedure TestRoundTo_Category10;

    [Test]
    procedure TestBeautifyPrice;

    [Test]
    procedure TestSameValue_True;

    [Test]
    procedure TestSameValue_False;

    { Median/Interquartile Tests }
    [Test]
    procedure TestMedian_Double_Odd;

    [Test]
    procedure TestMedian_Double_Even;

    [Test]
    procedure TestMedian_Integer_Odd;

    [Test]
    procedure TestMedian_Integer_Even;

    [Test]
    procedure TestMean;

    [Test]
    procedure TestInterq10;

    [Test]
    procedure TestInterq25;

    [Test]
    procedure TestInterq75;

    [Test]
    procedure TestInterq90;

    [Test]
    procedure TestInterq_SmallArray;

    [Test]
    procedure TestInterq_SingleElement;

    { Basic Math Tests }
    [Test]
    procedure TestFactorial_0;

    [Test]
    procedure TestFactorial_1;

    [Test]
    procedure TestFactorial_5;

    [Test]
    procedure TestFactorial_10;

    [Test]
    procedure TestCombinations;

    [Test]
    procedure TestCombinations_EdgeCases;

    [Test]
    procedure TestFactorial_20;

    [Test]
    procedure TestFactorial_Overflow_Asserts;

    { x86 ASM Tests }
    {$IFDEF CPUX86}
    [Test]
    procedure TestFastModulo;

    [Test]
    procedure TestMixBytes;
    {$ENDIF}

    { IsPanoramic Tests }
    [Test]
    procedure TestIsPanoramic_WithDimensions_NotPanoramic;

    [Test]
    procedure TestIsPanoramic_WithDimensions_IsPanoramic;

    [Test]
    procedure TestIsPanoramic_ZeroHeight;

    { Other Tests }
    [Test]
    procedure TestGenerateRandomBoolean;

    { Charts, animation }
    [Test]
    procedure TestRoundAxisStep_RoundNumbers;
    [Test]
    procedure TestRoundAxisStep_LineCount;
    [Test]
    procedure TestRoundAxisStep_EmptyChart;
    [Test]
    procedure TestEaseOutCubic_Curve;
    [Test]
    procedure TestEaseOutCubic_Clamped;
  end;

implementation

uses
  LightCore.Math;

{ Min/Max Tests }

procedure TTestLightCoreMath.TestMin3_AllDifferent;
begin
  Assert.AreEqual(1, Min3(3, 1, 2));
  Assert.AreEqual(1, Min3(1, 2, 3));
  Assert.AreEqual(1, Min3(2, 3, 1));
end;

procedure TTestLightCoreMath.TestMin3_AllSame;
begin
  Assert.AreEqual(5, Min3(5, 5, 5));
end;

procedure TTestLightCoreMath.TestMin3_TwoSame;
begin
  Assert.AreEqual(2, Min3(2, 2, 3));
  Assert.AreEqual(2, Min3(3, 2, 2));
end;

procedure TTestLightCoreMath.TestMin3S_Floats;
begin
  Assert.AreEqual(Single(1.5), Min3S(3.5, 1.5, 2.5));
  Assert.AreEqual(Single(-1.0), Min3S(-1.0, 0.0, 1.0));
end;

procedure TTestLightCoreMath.TestFind_Max_Integer;
begin
  { All 6 permutations of (1,2,3) — exercises every branch in the ASM/Pascal flow.
    These caught the historic x86 ASM bug where param 2/3 register order was swapped. }
  Assert.AreEqual(3, Find_Max(1, 2, 3), 'Find_Max(1,2,3)');
  Assert.AreEqual(3, Find_Max(1, 3, 2), 'Find_Max(1,3,2)');
  Assert.AreEqual(3, Find_Max(2, 1, 3), 'Find_Max(2,1,3)');
  Assert.AreEqual(3, Find_Max(2, 3, 1), 'Find_Max(2,3,1)');
  Assert.AreEqual(3, Find_Max(3, 1, 2), 'Find_Max(3,1,2)');
  Assert.AreEqual(3, Find_Max(3, 2, 1), 'Find_Max(3,2,1)');
  Assert.AreEqual(5, Find_Max(5, 5, 5), 'Find_Max(5,5,5)');
  Assert.AreEqual(-1, Find_Max(-5, -3, -1), 'Find_Max(-5,-3,-1)');
  Assert.AreEqual(0, Find_Max(-5, 0, -1), 'Find_Max(-5,0,-1)');
end;

procedure TTestLightCoreMath.TestFind_Max_Cardinal;
begin
  Assert.AreEqual(Cardinal(300), Find_Max(Cardinal(100), Cardinal(200), Cardinal(300)));
end;

procedure TTestLightCoreMath.TestFind_Max_Double;
begin
  Assert.AreEqual(Double(3.5), Find_Max(1.5, 2.5, 3.5));
end;

{ Range Tests }

procedure TTestLightCoreMath.TestNotHigherThan;
var
  Value: Integer;
begin
  Value:= 150;
  NotHigherThan(Value, 100);
  Assert.AreEqual(100, Value);

  Value:= 50;
  NotHigherThan(Value, 100);
  Assert.AreEqual(50, Value);
end;

procedure TTestLightCoreMath.TestNotSmallerThan_Integer;
var
  Value: Integer;
begin
  Value:= 5;
  NotSmallerThan(Value, 10);
  Assert.AreEqual(10, Value);

  Value:= 50;
  NotSmallerThan(Value, 10);
  Assert.AreEqual(50, Value);
end;

procedure TTestLightCoreMath.TestNotSmallerThan_Real;
var
  Value: Real;
begin
  Value:= 5.0;
  NotSmallerThan(Value, 10);
  Assert.AreEqual(Double(10.0), Double(Value));

  Value:= 50.0;
  NotSmallerThan(Value, 10);
  Assert.AreEqual(Double(50.0), Double(Value));
end;

procedure TTestLightCoreMath.TestEnsureZero;
var
  Value: Integer;
begin
  Value:= -5;
  EnsureZero(Value);
  Assert.AreEqual(0, Value);

  Value:= 5;
  EnsureZero(Value);
  Assert.AreEqual(5, Value);
end;

procedure TTestLightCoreMath.TestEnsureRange;
var
  Value: Integer;
begin
  Value:= 5;
  EnsureRange(Value, 10, 20);
  Assert.AreEqual(10, Value);

  Value:= 25;
  EnsureRange(Value, 10, 20);
  Assert.AreEqual(20, Value);

  Value:= 15;
  EnsureRange(Value, 10, 20);
  Assert.AreEqual(15, Value);
end;

{ Percent Tests }

procedure TTestLightCoreMath.TestProcentNormal;
begin
  { What is 10% of 20? Answer: 2 }
  Assert.AreEqual(Double(2), Double(ProcentNormal(10, 20)));
  { What is 25% of 100? Answer: 25 }
  Assert.AreEqual(Double(25), Double(ProcentNormal(25, 100)));
  { What is 100% of 50? Answer: 50 }
  Assert.AreEqual(Double(50), Double(ProcentNormal(100, 50)));
end;

procedure TTestLightCoreMath.TestProcentRepresent_Int64;
begin
  { 5 is what percent of 20? Answer: 25% }
  Assert.AreEqual(Double(25), Double(ProcentRepresent(Int64(5), Int64(20))));
  { 25 is what percent of 100? Answer: 25% }
  Assert.AreEqual(Double(25), Double(ProcentRepresent(Int64(25), Int64(100))));
  { 100 is what percent of 50? Answer: 200% }
  Assert.AreEqual(Double(200), Double(ProcentRepresent(Int64(100), Int64(50))));
end;

procedure TTestLightCoreMath.TestProcentRepresent_Extended;
begin
  Assert.AreEqual(Double(50), Double(ProcentRepresent(Extended(10), Extended(20))));
end;

{ Round Tests }

procedure TTestLightCoreMath.TestRoundEx_Up;
begin
  Assert.AreEqual(LongInt(3), RoundEx(2.5));
  Assert.AreEqual(LongInt(4), RoundEx(3.7));
end;

procedure TTestLightCoreMath.TestRoundEx_Down;
begin
  Assert.AreEqual(LongInt(2), RoundEx(2.4));
  Assert.AreEqual(LongInt(3), RoundEx(3.2));
end;

procedure TTestLightCoreMath.TestRoundEx_Exact;
begin
  Assert.AreEqual(LongInt(5), RoundEx(5.0));
end;

procedure TTestLightCoreMath.TestRoundEx_Negative;
begin
  { For negative numbers, Frac() returns negative values, so RoundEx
    behaves as "round toward positive infinity" }
  Assert.AreEqual(LongInt(-2), RoundEx(-2.3));
  Assert.AreEqual(LongInt(-2), RoundEx(-2.5));  { Frac(-2.5) = -0.5, not >= 0.50 }
  Assert.AreEqual(LongInt(-2), RoundEx(-2.7));
end;

procedure TTestLightCoreMath.TestRoundUp;
begin
  Assert.AreEqual(LongInt(3), RoundUp(2.1));
  Assert.AreEqual(LongInt(3), RoundUp(2.9));
  Assert.AreEqual(LongInt(2), RoundUp(2.0));  { No fractional part }
end;

procedure TTestLightCoreMath.TestRoundUp_Negative;
begin
  { For negative numbers, Frac() returns negative values
    RoundUp(-2.3): Frac = -0.3, not > 0, returns Trunc(-2.3) = -2
    This is actually ceiling behavior (smallest integer >= x) }
  Assert.AreEqual(LongInt(-2), RoundUp(-2.3));
  Assert.AreEqual(LongInt(-2), RoundUp(-2.7));
  Assert.AreEqual(LongInt(-2), RoundUp(-2.0));
end;

procedure TTestLightCoreMath.TestRoundDown;
begin
  Assert.AreEqual(LongInt(2), RoundDown(2.9));
  Assert.AreEqual(LongInt(2), RoundDown(2.1));
  Assert.AreEqual(LongInt(2), RoundDown(2.0));
end;

procedure TTestLightCoreMath.TestRoundDown_Negative;
begin
  { RoundDown uses Trunc which rounds toward zero }
  Assert.AreEqual(LongInt(-2), RoundDown(-2.3));
  Assert.AreEqual(LongInt(-2), RoundDown(-2.7));
  Assert.AreEqual(LongInt(-2), RoundDown(-2.0));
end;

procedure TTestLightCoreMath.TestRoundTo_Category5;
begin
  { 72 rounded to nearest 5 = 75 }
  Assert.AreEqual(LongInt(75), RoundTo(72, 5));
  { 71 rounded to nearest 5 = 75 }
  Assert.AreEqual(LongInt(75), RoundTo(71, 5));
end;

procedure TTestLightCoreMath.TestRoundTo_Category10;
begin
  { 72 rounded to nearest 10 = 80 }
  Assert.AreEqual(LongInt(80), RoundTo(72, 10));
  { 75 rounded to nearest 10 = 80 }
  Assert.AreEqual(LongInt(80), RoundTo(75, 10));
end;

procedure TTestLightCoreMath.TestBeautifyPrice;
begin
  { 341 -> 345 - 0.1 = 344.9 }
  Assert.AreEqual(Double(344.9), Double(BeautifyPrice(341)));
  { 346 -> 350 - 0.1 = 349.9 }
  Assert.AreEqual(Double(349.9), Double(BeautifyPrice(346)));
end;

procedure TTestLightCoreMath.TestSameValue_True;
begin
  Assert.IsTrue(SameValue(1.005, 1.005));
  Assert.IsTrue(SameValue(1.0, 1.005));  { Within 0.01 tolerance }
end;

procedure TTestLightCoreMath.TestSameValue_False;
begin
  Assert.IsFalse(SameValue(1.0, 1.02));  { Outside 0.01 tolerance }
  Assert.IsFalse(SameValue(1.0, 2.0));
end;

{ Median/Interquartile Tests }

procedure TTestLightCoreMath.TestMedian_Double_Odd;
var
  Arr: TDoubleDynArray;
begin
  Arr:= TDoubleDynArray.Create(4.1, 5.6, 7.2, 1.7, 9.3);
  Assert.AreEqual(Double(5.6), Median(Arr));
end;

procedure TTestLightCoreMath.TestMedian_Double_Even;
var
  Arr: TDoubleDynArray;
begin
  Arr:= TDoubleDynArray.Create(1.0, 2.0, 3.0, 4.0);
  Assert.AreEqual(Double(2.5), Median(Arr));
end;

procedure TTestLightCoreMath.TestMedian_Integer_Odd;
var
  Arr: TIntegerDynArray;
begin
  Arr:= TIntegerDynArray.Create(1, 2, 3, 4, 5);
  Assert.AreEqual(3, Median(Arr));
end;

procedure TTestLightCoreMath.TestMedian_Integer_Even;
var
  Arr: TIntegerDynArray;
begin
  Arr:= TIntegerDynArray.Create(1, 2, 3, 4);
  Assert.AreEqual(3, Median(Arr));  { (2+3)/2 = 2.5, rounded = 3 }
end;

procedure TTestLightCoreMath.TestMean;
var
  Arr: TIntegerDynArray;
begin
  Arr:= TIntegerDynArray.Create(10, 20, 30, 40);
  Assert.AreEqual(25, Mean(Arr));
end;

procedure TTestLightCoreMath.TestInterq25;
var
  Arr: TIntegerDynArray;
begin
  { For array [1,2,3,4,5,6,7,8,9,10,11,12], Q25 is around position 3 }
  Arr:= TIntegerDynArray.Create(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12);
  Assert.IsTrue(Interq25(Arr) > 0);  { Just verify it returns something reasonable }
end;

procedure TTestLightCoreMath.TestInterq10;
var
  Arr: TIntegerDynArray;
begin
  { For array with 20 elements, Q10 is at position 2 }
  Arr:= TIntegerDynArray.Create(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20);
  Assert.IsTrue(Interq10(Arr) <= Interq25(Arr));  { Q10 should be <= Q25 }
end;

procedure TTestLightCoreMath.TestInterq75;
var
  Arr: TIntegerDynArray;
begin
  Arr:= TIntegerDynArray.Create(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12);
  Assert.IsTrue(Interq75(Arr) > Interq25(Arr));  { Q75 should be greater than Q25 }
end;

procedure TTestLightCoreMath.TestInterq90;
var
  Arr: TIntegerDynArray;
begin
  { For array with 20 elements, Q90 is near the end }
  Arr:= TIntegerDynArray.Create(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20);
  Assert.IsTrue(Interq90(Arr) >= Interq75(Arr));  { Q90 should be >= Q75 }
end;

procedure TTestLightCoreMath.TestInterq_SmallArray;
var
  Arr: TIntegerDynArray;
begin
  { Test with small array (3 elements) - should not crash }
  Arr:= TIntegerDynArray.Create(5, 10, 15);
  Assert.IsTrue(Interq10(Arr) >= 5);
  Assert.IsTrue(Interq25(Arr) >= 5);
  Assert.IsTrue(Interq75(Arr) <= 15);
  Assert.IsTrue(Interq90(Arr) <= 15);
end;

procedure TTestLightCoreMath.TestInterq_SingleElement;
var
  Arr: TIntegerDynArray;
begin
  { Single element array - all quartiles should return that element }
  Arr:= TIntegerDynArray.Create(42);
  Assert.AreEqual(42, Interq10(Arr));
  Assert.AreEqual(42, Interq25(Arr));
  Assert.AreEqual(42, Interq75(Arr));
  Assert.AreEqual(42, Interq90(Arr));
end;

{ Basic Math Tests }

procedure TTestLightCoreMath.TestFactorial_0;
begin
  { 0! = 1 by mathematical definition }
  Assert.AreEqual(Int64(1), Factorial(0));
end;

procedure TTestLightCoreMath.TestFactorial_1;
begin
  Assert.AreEqual(Int64(1), Factorial(1));
end;

procedure TTestLightCoreMath.TestFactorial_5;
begin
  { 5! = 5*4*3*2*1 = 120 }
  Assert.AreEqual(Int64(120), Factorial(5));
end;

procedure TTestLightCoreMath.TestFactorial_10;
begin
  { 10! = 3628800 }
  Assert.AreEqual(Int64(3628800), Factorial(10));
end;

procedure TTestLightCoreMath.TestCombinations;
begin
  { C(5,2) = 5!/(3!*2!) = 120/(6*2) = 10 }
  Assert.AreEqual(Int64(10), Combinations(5, 2));
  { C(6,3) = 6!/(3!*3!) = 720/(6*6) = 20 }
  Assert.AreEqual(Int64(20), Combinations(6, 3));
end;

procedure TTestLightCoreMath.TestCombinations_EdgeCases;
begin
  { C(n,0) = 1 for any n }
  Assert.AreEqual(Int64(1), Combinations(5, 0));
  Assert.AreEqual(Int64(1), Combinations(10, 0));
  { C(n,n) = 1 for any n }
  Assert.AreEqual(Int64(1), Combinations(5, 5));
  { C(n,1) = n }
  Assert.AreEqual(Int64(7), Combinations(7, 1));
  { C(0,0) = 1 }
  Assert.AreEqual(Int64(1), Combinations(0, 0));
end;

procedure TTestLightCoreMath.TestFactorial_20;
begin
  { 20! = 2432902008176640000 (maximum value before Int64 overflow) }
  Assert.AreEqual(Int64(2432902008176640000), Factorial(20));
end;

procedure TTestLightCoreMath.TestFactorial_Overflow_Asserts;
begin
  { 21! overflows Int64. The function asserts n <= 20. }
  Assert.WillRaise(
    procedure
    begin
      Factorial(21);
    end,
    EAssertionFailed);
end;

{ x86 ASM Tests }
{$IFDEF CPUX86}
procedure TTestLightCoreMath.TestFastModulo;
begin
  { Verify register convention is correct for FastModulo(X, Y) := X mod Y }
  Assert.AreEqual(2, FastModulo(7, 5));          { 7 mod 5 = 2 }
  Assert.AreEqual(0, FastModulo(10, 5));         { 10 mod 5 = 0 }
  Assert.AreEqual(1, FastModulo(13, 4));         { 13 mod 4 = 1 }
  Assert.AreEqual(-2, FastModulo(-7, 5));        { signed: -7 mod 5 = -2 (Delphi truncated div) }
  Assert.AreEqual(7, FastModulo(7, 100));        { dividend < divisor }
end;

procedure TTestLightCoreMath.TestMixBytes;
begin
  { BlendPower = 0 -> pure FG }
  Assert.AreEqual(Byte(100), MixBytes(100, 200, 0));
  { BlendPower = 255 -> very close to pure BG (formula uses shr 8 so it's not exactly BG) }
  Assert.IsTrue(MixBytes(100, 200, 255) >= 199);
  { Symmetric midpoint blend: FG=BG -> result = FG (regardless of BlendPower) }
  Assert.AreEqual(Byte(50), MixBytes(50, 50, 128));
  Assert.AreEqual(Byte(50), MixBytes(50, 50, 0));
  Assert.AreEqual(Byte(50), MixBytes(50, 50, 255));
end;
{$ENDIF}

{ IsPanoramic Tests }

procedure TTestLightCoreMath.TestIsPanoramic_WithDimensions_NotPanoramic;
begin
  { 1920x1080 is wide but not panoramic (ratio ~1.78, needs >4) }
  Assert.IsFalse(IsPanoramic(1920, 1080), 'HD resolution should not be panoramic');
end;


procedure TTestLightCoreMath.TestIsPanoramic_WithDimensions_IsPanoramic;
begin
  { 8000x1000 has ratio 8:1 and width > 6000 }
  Assert.IsTrue(IsPanoramic(8000, 1000), '8000x1000 should be panoramic');
end;


procedure TTestLightCoreMath.TestIsPanoramic_ZeroHeight;
begin
  { Should return false, not crash with division by zero }
  Assert.IsFalse(IsPanoramic(1000, 0), 'Zero height should return false, not crash');
end;


{ Other Tests }

procedure TTestLightCoreMath.TestGenerateRandomBoolean;
var
  TrueCount, FalseCount, i: Integer;
begin
  TrueCount:= 0;
  FalseCount:= 0;

  { Run many times to ensure both values are possible }
  for i:= 1 to 1000 do
    if GenerateRandomBoolean
    then Inc(TrueCount)
    else Inc(FalseCount);

  { Both should have occurred at least once }
  Assert.IsTrue(TrueCount > 0, 'True should occur at least once');
  Assert.IsTrue(FalseCount > 0, 'False should occur at least once');
end;


{ Charts, animation }

{ 82000 / 4 = 20500, so the next round number: 25000. The small numbers show that it is not made for thousands only. }
procedure TTestLightCoreMath.TestRoundAxisStep_RoundNumbers;
begin
  Assert.AreEqual(Double(25000), RoundAxisStep(82000),  0.01);
  Assert.AreEqual(Double(50000), RoundAxisStep(130000), 0.01);
  Assert.AreEqual(Double(10000), RoundAxisStep(39000),  0.01);
  Assert.AreEqual(Double(100000), RoundAxisStep(390000), 0.01);
  Assert.AreEqual(Double(1),     RoundAxisStep(4),      0.0001, 'exactly 4 lines');
  Assert.AreEqual(Double(2.5),   RoundAxisStep(4.1),    0.0001);
  Assert.AreEqual(Double(0.05),  RoundAxisStep(0.13),   0.0001);
end;


procedure TTestLightCoreMath.TestRoundAxisStep_LineCount;
begin
  Assert.AreEqual(Double(10),  RoundAxisStep(82, 10), 0.0001, '8 lines');
  Assert.AreEqual(Double(100), RoundAxisStep(82, 1),  0.0001, 'no line but the one at 0');
  Assert.AreEqual(Double(50),  RoundAxisStep(82, 2),  0.0001, '1 line');
end;


procedure TTestLightCoreMath.TestRoundAxisStep_EmptyChart;
begin
  Assert.AreEqual(Double(1),    RoundAxisStep(0),           0.0001);
  Assert.AreEqual(Double(1000), RoundAxisStep(-5, 4, 1000), 0.0001);
end;


{ 1 - (1 - 0.5)^3 = 0.875 and 1 - 0.75^3 = 0.578125. A linear easing gives 0.5 and 0.25. }
procedure TTestLightCoreMath.TestEaseOutCubic_Curve;
begin
  Assert.AreEqual(Double(0),        Double(EaseOutCubic(0)),    0.0001);
  Assert.AreEqual(Double(0.578125), Double(EaseOutCubic(0.25)), 0.0001);
  Assert.AreEqual(Double(0.875),    Double(EaseOutCubic(0.5)),  0.0001);
  Assert.AreEqual(Double(1),        Double(EaseOutCubic(1)),    0.0001);
end;


procedure TTestLightCoreMath.TestEaseOutCubic_Clamped;
begin
  Assert.AreEqual(Double(0), Double(EaseOutCubic(-0.5)), 0.0001);
  Assert.AreEqual(Double(1), Double(EaseOutCubic(1.5)),  0.0001);
end;


initialization
  TDUnitX.RegisterTestFixture(TTestLightCoreMath);

end.
