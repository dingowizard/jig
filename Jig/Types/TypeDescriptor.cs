using System.Collections;
using System.Diagnostics;
using System.Reflection;
namespace Jig.Types;

public class TypeDescriptor {
    
    public virtual Type ClrType {get; protected set;}
    
    public virtual Func<SchemeValue, bool> Predicate {get; protected set;}
    
    public virtual Func<SchemeValue, object> ConvertArg {get; protected set;}
    
    // TODO: why are these properties rather than methods?
    public virtual Func<object, SchemeValue> WrapReturn {get; protected set;}

    public static TypeDescriptor SchemeValue => new SchemeValueTypeDescriptor();

}


// public class TypeDescriptor<T, TU> : TypeDescriptor where TU : LiteralExpr<T> where T : notnull {
//     public override Type ClrType => typeof(T);
//     bool IsInstanceOfGenericType(object obj, Type genericType)
//     {
//         var type = obj.GetType();
//
//         while (type != null)
//         {
//             if (type.IsGenericType &&
//                 type.GetGenericTypeDefinition() == genericType)
//             {
//                 return true;
//             }
//
//             type = type.BaseType;
//         }
//
//         return false;
//     }
//     public TypeDescriptor(Func<T, TU> func) {
//         _cstor = func;
//         WrapReturn = _wrap;
//         Predicate = (sv) => {
//             if (IsInstanceOfGenericType(sv, typeof(LiteralExpr<>))) {
//                 dynamic d = sv; // TODO: is there a better way? Maybe a non-generic interface implemented by LiteralExpr or even SchemeValue
//                 return ClrType.IsAssignableFrom(d.Value.GetType());
//             }
//             return false;
//         };
//         ConvertArg = sv => {
//             if (IsInstanceOfGenericType(sv, typeof(LiteralExpr<>))) {
//                 dynamic d = sv;
//                 return d.Value;
//             }
//             throw new Exception($"Can't convert from {sv.GetType()} to {ClrType}");
//         };
//     }
//
//     private Func<T, TU> _cstor;
//     
//     
//     public override Func<object, bool> Predicate {get; protected set;}
//     
//     public override Func<SchemeValue, object> ConvertArg {get; protected set;}
//
//     public override Func<object?, SchemeValue> WrapReturn {get; protected set;} 
//
//     private object _wrap(object? obj) {
//         switch (obj) {
//             case null: return false;
//             case T val: return _cstor(val);
//             default: throw new Exception($"expected a {ClrType.Name}, but got {obj.GetType()}");
//         }
//     }
//     
// }








public class SchemeValueTypeDescriptor<T> : TypeDescriptor where T : SchemeValue {
    
    public SchemeValueTypeDescriptor() {
        Predicate = (sv) => {
            if (sv is T) return true;
            else return false;
        };
        ConvertArg = (sv) => sv;
        WrapReturn = (obj) => {
            switch (obj) {
                case T sv: return sv;
                case null: throw new Exception($"expected a SchemeValue, but got null");
                default: throw new Exception($"expected a SchemeValue, but got {obj.GetType()}");
            }
            ;
        };

    }
    public override Type ClrType => typeof(T);

    public override Func<SchemeValue, bool> Predicate {get; protected set;}
    
    public override Func<SchemeValue, object> ConvertArg {get; protected set;}

    public override Func<object, SchemeValue> WrapReturn {get; protected set;}

}
public class SchemeValueTypeDescriptor : TypeDescriptor {
    
    
    public override Type ClrType => typeof(SchemeValue);

    public override Func<SchemeValue, bool> Predicate => _predicate;
    
    public override Func<SchemeValue, object> ConvertArg => _convertArg;

    public override Func<object, SchemeValue> WrapReturn => _wrapReturn;

    private bool _predicate(SchemeValue sv) { return true; }

    private object _convertArg(SchemeValue sv) {
        Console.WriteLine($"SchemeValueTypeDescriptor: NOT converting {sv.GetType()} to anything");
        return sv;
    }

    private SchemeValue _wrapReturn(object obj) {
        switch (obj) {
            case Jig.SchemeValue sv: return sv;
            case null: throw new Exception($"expected a SchemeValue, but got null");
            default: throw new Exception($"expected a SchemeValue, but got {obj.GetType()}");
        }
    }
}

// public class ArrayTypeDescriptor : TypeDescriptor {
//     
//     // TODO: this should be built out of the Generic Type Descriptor and the TypeDescriptor for string. We'll get there
//
//     public ArrayTypeDescriptor(TypeDescriptor elementType) {
//         ElementTypeDescriptor = elementType;
//         
//         // this represents ToArray<TElement>()
//         ArrayMethod = typeof(Enumerable)
//             .GetMethod(nameof(Enumerable.ToArray))!
//             .MakeGenericMethod(ElementTypeDescriptor.ClrType);
//
//         // this represents Cast<TElement>()
//         CastMethod = typeof(Enumerable)
//             .GetMethod(nameof(Enumerable.Cast))!
//             .MakeGenericMethod(ElementTypeDescriptor.ClrType);
//     }
//     
//     public MethodInfo CastMethod {get;}
//     public MethodInfo ArrayMethod {get;}
//     public TypeDescriptor ElementTypeDescriptor {get; set;}
//
//     public override Type ClrType => ElementTypeDescriptor.ClrType.MakeArrayType();
//
//     private bool _predicate(object sv) {
//         if (sv is IEnumerable<object> arr) {
//             foreach (var v in arr) {
//                 if (ElementTypeDescriptor.Predicate(v).Equals(false)) {
//                     return false;
//                 }
//             }
//             return true;
//         }
//         return false;
//     }
//
//     private object _convertArg(SchemeValue sv) {
//
//         IEnumerable<SchemeValue> schemeEnumerable = sv as IEnumerable<SchemeValue> ?? throw new Exception();
//
//         var typedEnumerable = CastMethod.Invoke(null, new object[] { schemeEnumerable.Select(x => ElementTypeDescriptor.ConvertArg(x)) });
//         Debug.Assert(typedEnumerable != null);
//         var result = ArrayMethod.Invoke(null, new object[] { typedEnumerable });
//         Debug.Assert(result != null);
//         return result;
//
//     }
//
//     private SchemeValue _wrapReturn(object obj) {
//             if (obj is null) throw new Exception($"expected an array of {ElementTypeDescriptor.ClrType.Name}, but got null");
//             if (obj is Array array) {
//                 if (array.GetType().GetElementType() == ElementTypeDescriptor.ClrType) {
//                     System.Collections.Generic.List<SchemeValue> elements = [];
//                     foreach (var x in array) {
//                         elements.Add(ElementTypeDescriptor.WrapReturn(x));
//                     }
//                     return new Vector(elements);
//                 }
//                 throw new Exception($"expected an array of type {ElementTypeDescriptor.ClrType}, but got {array.GetType().GetElementType()}");
//             }
//
//             throw new Exception($"expected an array.");
//     }
//     
//     public override Func<SchemeValue, bool> Predicate => _predicate;
//     
//     public override Func<SchemeValue, object> ConvertArg => _convertArg;
//
//     public override Func<object, SchemeValue> WrapReturn => _wrapReturn;
//
// }
public class GenericTypeDescriptor : TypeDescriptor {

    public GenericTypeDescriptor(Type openGeneric, TypeDescriptor[] typeDescriptorsForTypeArgs) {
        ClrType = openGeneric;
        ChildDescriptors = typeDescriptorsForTypeArgs;
        TypeArguments = typeDescriptorsForTypeArgs.Select(td => td.ClrType).ToArray();
    }
    
    public TypeDescriptor[] ChildDescriptors {get;}
    
    public Type[] TypeArguments {get;}
    
}