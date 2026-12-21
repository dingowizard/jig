using System.Collections;
using System.Diagnostics.CodeAnalysis;
using Jig.Types;

namespace Jig;

public class Vector : SchemeValue, IEnumerable<object>, IHasTypeDescriptor {

    public Vector() {
        Elements = [];
    }

    public Vector(IEnumerable<object> xs)
    {
        Elements = [.. xs];
    }

    public bool TryGetAtIndex(int i, [NotNullWhen(returnValue: true)] out object? result) {
        if (i >= Elements.Length) {
            result = null;
            return false;
        }
        result = Elements[i];
        return true;

    }

    public int Length => Elements.Length;

    public object[] Elements {get;}

    public override string Print() => $"#({string.Join(' ', this.Select(x => SchemeValue.PrintValue(x)))})";

    public IEnumerator<object> GetEnumerator() {
        foreach (var x in Elements) {
            yield return x;
        }

    }

    IEnumerator IEnumerable.GetEnumerator() {
        return this.GetEnumerator();
    }

    public static TypeDescriptor TypeDescriptor {get;} = new SchemeValueTypeDescriptor<Vector>();
} // class Vector

