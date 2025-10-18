;; Partner 1: AMAL THONNIPARAMBIL MADHUSUDHANAN
;; Student ID: 001425430
;; Date of birth (day/month/year): 18/01/2006

;; partner 2: LEEZA MACWAN
;; Student ID: 001418490
;; Date of birth (day/month/year): 24/06/2006

;; Data format of the code: Name, Mother, Father, Date of birth, Date of death.
;; An empty list means Unknown.

;; Maternal branch
(define Mb
  '(((Mary Blake) ((Ana Ali) (Theo Blake)) ((17 9 2022) ()))
  ((Ana Ali) ((Ada West) (Md Ali)) ((4 10 1995) ()))
  ((Theo Blake) ((Mary Jones) (Tom Blake)) ((9 5 1997) ()))
  ((Greta Blake) ((Mary Jones) (Tom Blake)) ((16 3 1999) ()))
  ((Mary Jones) (() ()) ((12 5 1967) (19 5 2024)))
  ((Tom Blake) (() ()) ((17 1 1964) ()))
  ((Ada West) (() ()) ((22 8 1973) ()))
  ((Md Ali) (() ()) ((14 2 1972) (2 5 2023)))
  ((Ned Bloom) (() ()) ((23 04 2001) ()))
  ((John Bloom) ((Greta Blake) (Ned Bloom)) ((5 12 2023) ()))))

;; Paternal branch
(define Pb
  '(((John Smith) ((Jane Doe) (Fred Smith)) ((1 12 1956) (3 3 2021))) 
  ((Ana Smith) ((Jane Doe) (Fred Smith)) ((6 10 1958) ()))
  ((Jane Doe) ((Eve Talis) (John Doe)) ((2 6 1930) (4 12 1992)))
  ((Fred Smith) ((Lisa Brown) (Tom Smith)) ((17 2 1928) (13 9 2016)))
  ((Eve Talis) (() ()) ((15 5 1900) (19 7 1978)))
  ((John Doe) (() ()) ((18 2 1899) (7 7 1970))) 
  ((Lisa Brown) (() ()) ((31 6 1904) (6 3 1980)))  
  ((Tom Smith) (() ()) ((2 8 1897) (26 11 1987)))
  ((Alan Doe) ((Eve Talis) (John Doe)) ((8 9 1932) (23 12 2000)))
  ((Mary Doe) (() (Alan Doe)) ((14 4 1964) ()))))

;; C1: Return a list of all members in the maternal branch
(define   (lst-mb mb)
  
  (if  (null? mb) ;checking if the list is empty
      '() ; if its empty returning an empty list
      (cons (caar mb) (lst-mb (cdr mb))))) ;this recursive step recursively add the first most elements name to the result

;; C2: Return a list of all members in the paternal branch
(define (lst-pb pb)
  (map (lambda (x) (car x)) pb)) ; mapping over the whole list and extract the name of each member

;; C3: Return a list of all members of both branches
(define (append-lst list1 list2)
  (define (helper list1 acc) 
    (if (null? list1) ; cheching if the list is empty
        
        acc ;returning the accumulated list if it is
        (helper (cdr list1) (cons (car list1) acc)))) ; recursively add the element to the accumulator
  (helper list1 list2)) ;starting the helper function with initial list and accumulator

(define (lst-all mb pb)
  (map (lambda (x) (car x)) (append-lst mb pb))) ; combine both branches and take or extract names from them

;; Combine maternal and paternal branches into a single list
(define all-members (append-lst Mb Pb)) ; combining Mb and Pb into all-members

;; A1: Return a list of all parents in both branches
(define (parents lst)
  (cond
   
    ((null? lst) '()) ; returning empty list if the list is empty
    
    ((or (not (null? (cadar lst))) (not (null? (caddar lst)))) ; checking if either father or mother is known
       
       (cons (car lst) (parents (cdr lst)))) ;if they are  parents adding to the list

    (else (parents (cdr lst))))) ; if not continue searching for it

;; A2: Return all living members of both branches
(define (living-members lst)
  (filter (lambda (x) 
            (let ((death-date (cadr (caddr x)))) ; Access the death date
              
              (null? death-date))) ; Check if the death date is empty or not
          lst)); filter out the members with a death date

;; A3: Return a list of the current age of all living members
(define (current-age lst)
  (define (calculate-age dob)
    (let ((current-year 2025)) ; Assuming the current year is 2023
      
      (- current-year (caddr dob)))) ; Extract the year from the birth date
  (map (lambda (x) 
         (let ((birth-date (car (caddr x)))) ; Access the birth date
           (list (car x) (calculate-age birth-date)))) ; returning list of members name and age
       (living-members lst))) ; apply to all the living members

;; A4: Return a list of members with birthdays in the same month as your birthday
(define (same-birthday-month lst month)
  (filter (lambda (x)
            
            (let ((birth-date (car (caddr x)))) ; Access the birth date
              (= (cadr birth-date) month))) ; Check if the birth month matches
          lst)); filter out members with matching birth month

;; A5: Sort members by last name (Maternal Branch Only)
(define (sort-by-last lst)
  (define (get-last-name name)
    
    (let ((name-list name)) ;; Name is stored as a list, e.g., '(Mary Blake)
      (if (and (pair? name-list) (> (length name-list) 1))
          
          (symbol->string (cadr name-list)) ;; Get the last name
          (symbol->string (car name-list))))) ;; In case there's no last name
  
  (sort lst (lambda (x y) (string<? (get-last-name (car x)) (get-last-name (car y)))))) ; sort by the last name

;; A6: Return a new family tree with the name "John" changed to "Juan"
(define (change-name-to-Juan lst old-name new-name)
  (map (lambda (x)
         
         (let ((name (car x))) ; Extract the name list
           
           (if (equal? (car name) old-name) ; Check if the first name matches 'John'
               (cons (cons new-name (cdr name)) (cdr x)) ; Replace 'John' with 'Juan'
               x))) ; or else keep the member unchanged
       lst)); apply to all the members

;; B1: Return a list of all children in both branches
(define (children lst)
  
  (filter (lambda (x) (or (not (null? (cadr x))) (not (null? (caddr x))))) lst)) ; filter out members with known parents

;; B2: Return the oldest living member of the paternal branch
(define (oldest-living-member lst)
  (define (get-age dob)
    
    (let ((current-year 2023)) ; Assuming the current year is 2023
      (- current-year (caddr dob)))) ; Extract the year from the birth date
  
  (car (sort (living-members lst) 
             (lambda (x y) (> (get-age (car (caddr x))) (get-age (car (caddr y)))))))); sort by age and return the oldest member


;; B3: Return the average age at death of members in the paternal branch
(define (average-age-on-death lst)
  (define (get-age-at-death dob dod)
    (- (caddr dod) (caddr dob))) ; Calculate age at death
  
  (let ((deceased (filter (lambda (x) (not (null? (cadr (caddr x))))) lst))) ; filter out the decreased member
    (/ (apply + (map (lambda (x) (get-age-at-death (car (caddr x)) (cadr (caddr x)))) deceased))
       (length deceased))))

;; B4: Return a list of members with birthdays in the same month as your birthday
(define (birthday-month-same lst month)
  (filter (lambda (x)
            
            (let ((birth-date (car (caddr x)))) ; Access the birth date
              
              (= (cadr birth-date) month))) ; Check if the birth month matches or not
          lst)) ; filter out members with bith month matching

;; B5: Return a sorted list of members by their first names (Paternal Branch Only)
(define (sort-by-first lst)
  
  (sort lst (lambda (x y) (string<? (symbol->string (caar x)) (symbol->string (caar y)))))) ; sort by first name
;; B6: Return a new family tree with the name "Mary" changed to "Maria"
(define (change-name-to-Maria lst old-name new-name)
  (map (lambda (x)
         
         (let ((name (car x))) ; Extract the name list
           
           (if (equal? (car name) old-name) ; Check if the first name matches 'John'
               (cons (cons new-name (cdr name)) (cdr x)) ; Replace 'John' with 'Juan'
               x))) ; Otherwise, keep the member unchanged
       lst)) ; applying to all the members

;; Executing each function
(display "C1: Maternal Branch Members: ") (lst-mb Mb)
(display "C2: Paternal Branch Members: ") (lst-pb Pb)
(display "C3: All Members: ") (lst-all Mb Pb)

(display "A1: Parents in Both Branches: ") (parents all-members)
(display "A2: Living Members in Both Branches: ") (living-members all-members)
(display "A3: Current Age of Living Members: ") (current-age all-members)
(display "A4: Members with Birthday in January: ") (same-birthday-month all-members 01)

(display "A5: Sorted by Last Name (Maternal Branch Only): ") (sort-by-last Mb)
(display "A6: Change John to Juan: ") (change-name-to-Juan all-members 'John 'Juan)
(display "B1: Children in Both Branches: ") (children all-members)
(display "B2: Oldest Living Member in Paternal Branch: ") (oldest-living-member Pb)
(display "B3: Average Age at Death in Paternal Branch: ") (average-age-on-death Pb)
(display "B4: Members with Birthday in June: ") (birthday-month-same all-members 06)
(display "B5: Sorted by First Name (Paternal Branch Only): ") (sort-by-first Pb)
(display "B6: Change Mary to Maria: ") (change-name-to-Maria all-members 'Mary 'Maria)

