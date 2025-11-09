#import "constant.typ": semver-regex-choice

#let valid(v, loose: true) = {
  v = v.trim(regex("\s"))
  return v.replace(semver-regex-choice(loose: loose), "", count: 1) == ""
}

#let parse(v, loose: true) = {
  assert(valid(v, loose: loose), message: "Invalid Version: " + v)
  return v.match(semver-regex-choice(loose: loose)).captures
}
#let major(v, loose: true) = parse(v, loose: loose).at(0)
#let minor(v, loose: true) = parse(v, loose: loose).at(1)
#let patch(v, loose: true) = parse(v, loose: loose).at(2)
#let prerelease(v, loose: true) = parse(v, loose: loose).at(3)
#let build(v, loose: true) = parse(v, loose: loose).at(4)

#let clean(v, loose: true) = {
  let parsed = parse(v, loose: loose)
  return (
    parsed.at(0)
      + "."
      + parsed.at(1)
      + "."
      + parsed.at(2)
      + if type(parsed.at(3)) == str { "-" + parsed.at(3) }
      + if type(parsed.at(4)) == str { "+" + parsed.at(4) }
  )
}

#let inc(v, release, prerelease: none, build: none, loose: true) = {
  let parsed = parse(v, loose: loose)
  assert(
    release in ("major", "minor", "patch"),
    message: "Invalid Release: " + release,
  )
  return (
    if release == "major" {
      str(int(parsed.at(0)) + 1) + ".0.0"
    } else if release == "minor" {
      parsed.at(0) + "." + str(int(parsed.at(1)) + 1) + ".0"
    } else {
      parsed.at(0) + "." + parsed.at(1) + "." + str(int(parsed.at(2)) + 1)
    }
      + if type(prerelease) == str { "-" + prerelease }
      + if type(build) == str { "+" + build }
  )
}

#let diff(a, b, loose: true) = {
  let a-parsed = parse(a, loose: loose)
  let b-parsed = parse(b, loose: loose)
  return if cmp-base(int(a-parsed.at(0)), int(b-parsed.at(0))) != 0 {
    "major"
  } else if cmp-base(int(a-parsed.at(1)), int(b-parsed.at(1))) != 0 {
    "minor"
  } else if cmp-base(int(a-parsed.at(2)), int(b-parsed.at(2))) != 0 {
    "patch"
  } else if cmp-prerelease(a-parsed.at(3), b-parsed.at(3)) != 0 {
    "prerelease"
  } else { none }
}

#let cmp-base(a, b) = (
  if a == b { 0 } else if a > b { 1 } else { 2 }
)
#let is-digit(a) = (
  a != "" and a.replace(regex("^\d+$"), "") == ""
)
#let cmp-identify(a, b) = {
  return if is-digit(a) and is-digit(b) {
    cmp-base(int(a), int(b))
  } else if is-digit(b) {
    1
  } else if is-digit(a) {
    2
  } else {
    cmp-base(a, b)
  }
}
#let cmp-prerelease(a, b) = {
  if a == b { return 0 }
  if a == none { return 1 }
  if b == none { return 2 }
  let a-array = a.split(".")
  let b-array = b.split(".")
  for i in range(calc.min(a-array.len(), b-array.len())) {
    let res = cmp-identify(a-array.at(i), b-array.at(i))
    if res != 0 { return res }
  }
  return cmp-base(a-array.len(), b-array.len())
}

#let compare(a, b, loose: true) = {
  let res = 0
  let a-parsed = parse(a, loose: loose)
  let b-parsed = parse(b, loose: loose)
  for pos in range(3) {
    res = cmp-base(int(a-parsed.at(pos)), int(b-parsed.at(pos)))
    if res != 0 { return res }
  }
  return cmp-prerelease(a-parsed.at(3), b-parsed.at(3))
}
#let eq(a, b, loose: true) = (compare(a, b, loose: loose) == 0)
#let gt(a, b, loose: true) = (compare(a, b, loose: loose) == 1)
#let lt(a, b, loose: true) = (compare(a, b, loose: loose) == 2)
#let neq(a, b, loose: true) = (compare(a, b, loose: loose) != 0)
#let gte(a, b, loose: true) = (compare(a, b, loose: loose) != 2)
#let lte(a, b, loose: true) = (compare(a, b, loose: loose) != 1)

#let sort(versions, loose: true) = (
  versions.sorted(by: (a, b) => lte(a, b, loose: loose))
)
#let rsort(versions, loose: true) = (
  versions.sorted(by: (a, b) => gte(a, b, loose: loose))
)
