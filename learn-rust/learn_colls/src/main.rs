#![allow(dead_code)]
pub mod learn_dict;

fn vectors_demo() {
    let mut cookies = vec![
        String::from("Chocolate Chip"),
        String::from("Snicker Doddle"),
    ];
    let calories = vec![200, 220];

    /*
    The below code will not compile because it is trying to move the string value
    at 0th index to another variable called cc. But this would render the original
    vector useless. So this is not allowed. Instead I have to borrow the value.
     */
    // let cc = cookies[0];
    let cc = &cookies[0];

    /*
    This will work because it copies the integer value at 0th index.
     */
    let cal = calories[0];

    println!("This yummy {cc} cookie has {cal} calories.");

    cookies.push(String::from("Oatmeal Raisin"));
    println!("{:?}", cookies);

    let oatr = cookies.get(2);
    match oatr {
        Some(cookie) => println!("Got cookie {cookie}"),
        None => println!("No cookie for you!"),
    }

    if let Some(cookie) = cookies.get(20) {
        println!("This code is unreachable {cookie}");
    }

    // for will move v and v cannot be used ever after for is done with it
    let v = vec![1, 2, 3];
    for x in v {
        println!("{x}");
    }
    // println!("{:?}", v);

    // for is borrowing u, so everything is fine
    let u = vec![1, 2, 3];
    for x in &u {
        println!("{x}");
    }
    println!("{:?}", u);

    // I can even change the elements while iterating over them using the special
    // deference operator *
    let mut w = vec![1, 2, 3];
    for x in &mut w {
        *x += 10;
    }
    println!("{:?}", w);

    // To get around the limitation of uniform datatypes in vector I can store
    // enum in a vector
    #[derive(Debug)]
    enum Feature {
        Categorical(String),
        Numeric(f32),
    }
    let features = vec![
        Feature::Categorical(String::from("True")),
        Feature::Numeric(3.2),
    ];
    println!("{:?}", features);

    println!("Done");
}

fn main() {
    learn_dict::ex1();
}
