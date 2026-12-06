// The backend embeds this module as source in generated executables.
#[allow(dead_code)]
#[path = "../src/compiler/standalone/integer.rs"]
mod standalone;

use num_bigint::BigInt;
use num_integer::Integer as _;
use standalone::Integer;

#[test]
fn standalone_floor_division_matches_bigint_across_limb_boundaries() {
    let large = BigInt::parse_bytes(
        b"9876543210987654321098765432109876543210987654321098765432109876543210",
        10,
    )
    .unwrap();
    let divisors = [
        999_999_999,
        1_000_000_000,
        1_234_567_891,
        18_446_744_073,
        18_446_744_074,
        u128::from(u64::MAX) + 1,
        123_456_789_012_345_678_901_234_567_891,
    ];
    for divisor in divisors.map(BigInt::from) {
        for dividend in [&divisor - 1u8, large.clone(), &large * &divisor] {
            for lhs in [&dividend, &-&dividend] {
                for rhs in [&divisor, &-&divisor] {
                    let (quotient, remainder) = lhs.div_mod_floor(rhs);
                    let left = Integer::parse(&lhs.to_string()).unwrap();
                    let right = Integer::parse(&rhs.to_string()).unwrap();
                    assert_eq!(left.div_floor(&right).to_string(), quotient.to_string());
                    assert_eq!(left.mod_floor(&right).to_string(), remainder.to_string());
                }
            }
        }
    }
}
