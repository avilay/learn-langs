use std::collections::HashMap;

pub fn ex1() {
    let mut count = HashMap::new();
    let message = "she sells sea shells by the sea shore";

    for letter in message.chars() {
        *count.entry(letter).or_insert(0) += 1;
    }

    println!("Number of occurrences of each letter:");
    for (letter, count) in &count {
        println!("{letter}: {count}");
    }
}

#[derive(Debug, Clone, Hash, Eq, PartialEq)]
struct Cookie {
    flavor: String,
    calories: i32,
}

pub fn ex2() {
    let mut cookies = HashMap::new();
    cookies.insert(
        1,
        Cookie {
            flavor: String::from("Chocolate Chip"),
            calories: 200,
        },
    );
    cookies.insert(
        3,
        Cookie {
            flavor: String::from("Snicker Doodle"),
            calories: 220,
        },
    );
    cookies.insert(
        5,
        Cookie {
            flavor: String::from("Oatmeal Raisin"),
            calories: 180,
        },
    );

    let default_cookie = Cookie {
        flavor: String::from("Vanilla"),
        calories: 150,
    };

    for cookie_id in 1..7 {
        let cookie = cookies.entry(cookie_id).or_insert(default_cookie.clone());
        cookie.flavor.push_str(" Chocolate");
    }

    for (cookie_id, cookie) in &cookies {
        println!("[{cookie_id}]: {cookie:?}");
    }

    if !cookies.contains_key(&100) {
        println!("Cookie ID 100 is not present.");
    } else {
        println!("How did this happen?!?");
    }

    cookies.remove(&6);
    println!("After removing...");
    for (cookie_id, cookie) in &cookies {
        println!("[{cookie_id}]: {cookie:?}");
    }

    let query = [1, 5, 7];
    for cookie_id in &query {
        match cookies.get(cookie_id) {
            Some(cookie) => println!("{cookie:?}"),
            None => println!("{cookie_id} does not exist!"),
        }
    }
}

pub fn ex3() {
    // Use Cookie object as the hash key
    // struct should implement Hash, Eq, and PartialEq traits
    let cookie_jar = HashMap::from([
        (
            Cookie {
                flavor: String::from("Chocolate Chip"),
                calories: 200,
            },
            10,
        ),
        (
            Cookie {
                flavor: String::from("Snicker Doodle"),
                calories: 220,
            },
            4,
        ),
    ]);

    for (cookie, num) in &cookie_jar {
        println!("There are {num} {cookie:?} cookies in the cookie jar.");
    }
}

pub fn ex4() {
    let mut hsh = HashMap::new();
    hsh.insert(String::from("Strange"), 10);
    hsh.insert(String::from("Charmed"), 11);

    let strange_key = String::from("Strange");
    hsh.entry(strange_key).and_modify(|e| *e += 1);
}

pub fn ex5() {
    let mut hsh = HashMap::new();
    hsh.insert(1, String::from("one"));
    let tp = hsh.remove(&1);
    assert_eq!(Some(String::from("one")), tp);
    assert_eq!(None, hsh.remove(&2));
}
