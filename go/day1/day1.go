package main

import (
	"fmt"
	"os"
)

func main() {
	fmt.Println("Hello world from day1!")
	bytes, error := os.ReadFile("day1.txt")

	if error == nil {
		stringContents := string(bytes)
		fmt.Println("Just read contents:", stringContents)
	} else {
		fmt.Print(error)
	}
}
