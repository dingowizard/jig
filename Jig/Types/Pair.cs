using System.Text;

namespace Jig;

public class Pair : SchemeValue, IPair {

    public static IPair Cons(object car, object cdr) {
        if (cdr is SchemeValue sv) {
            return sv.Prepend(car);
        } else {
            return new Pair(car, cdr);
        }
    }

    internal Pair(object car, object cdr) {
        Car = car;
        Cdr = cdr;
    }

    public override bool Equals(object? obj) {
        if (obj is null) return false;
        if (obj is Pair p) {
            return p.Car.Equals(this.Car) && p.Cdr.Equals(this.Cdr);
        }
        return false;
    }
    public override int GetHashCode() {
        int hash = Car.GetHashCode();
        unchecked {

            hash = hash * 31 + Cdr.GetHashCode();
        }

        return hash;
    }


    public object Car {get; set;}
    public object Cdr {get; set;}

    public override string Print() {
        StringBuilder sb = new("(");
        Pair pair = this;
        sb.Append(SchemeValue.PrintValue(pair.Car));
        while (pair.Cdr is Pair cdr) {
            pair = cdr;
            sb.Append(" " + SchemeValue.PrintValue(pair.Car));
        }
        sb.Append(" . " + SchemeValue.PrintValue(pair.Cdr) + ")");
        return sb.ToString();

    }

}