people = c("Djokovic","Federe","Thiem","Zverev","Barty","Kenin","Halep","Muguruza")
print(people)
typeof(people)

numbers=c(10,20,30,40)
numbers[numbers>20]
numbers[-1]

odds=seq(1,20,2)
print(odds)

evens = seq(2,20,2)
print(evens)

vowels=c("a","e","i","o","u")
print(vowels[1])
print(length(vowels))
print(vowels[length(vowels)])
print(vowels[2:4])
print(vowels[c(1,3,5)])
print(vowels[10])
print(vowels[-3])

shoe_sizes = c(5.5, 11, 7, 8, 4)
filter = c(TRUE, FALSE, FALSE, FALSE, TRUE)
print(shoe_sizes[filter])
shoe_is_small = (shoe_sizes<6)
print(shoe_is_small)
print(shoe_sizes[shoe_is_small])
print(shoe_sizes[shoe_sizes>6])

person = list(
  first_name = "Ada",
  job = "Programmer",
  salary = 100000,
  carparking_permit = TRUE
)
typeof(person)

print(person)
names(person)
colnames(person) 
person$first_name
person$job

a=person[["salary"]]
b=person["salary"]

typeof(a)
typeof(b)

animals = list("Aardvark","Baboon","Camel")
typeof(animals)

print(animals)
animals[1]
animals[[1]]
is.list(animals)
is.list(animals[1])
is.list(animals[[1]])
is.character(animals[[1]])


name= c("yunika","Deepa")
print(name)

A = list(
  first_name = "Aruna",
  address = "mahankal"
)
print(A)

B = list(
  1,2,3,4,list(3,67)
)
print(B)


D = list(
  1,2,3,4,c(3,67)
)
print(D)

E = c(1,2,4, list(0,5,4))
print(E)


