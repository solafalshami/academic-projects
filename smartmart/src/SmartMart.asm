; SmartMart POS and Inventory Management System
; Linux i386 / NASM ELF32 / direct int 0x80 system calls.
; AI-assisted port of the user-supplied Windows release; retain this history.
; I/O routines preserve all registers except getchar (EAX result).
; Formatter: ECX=format, EDX=argument 1, ESI=argument 2, EDI=argument 3.
; Supported specifiers are %u, %s and %-10s for trusted static formats.
; read_number: EAX=value, EDX=0 valid / 1 invalid / 2 EOF or read error.
; Money is stored in whole RM. Member discount=floor(subtotal/10).
; Session-only state; stock <=999, sales <=999999999, transactions <=999999.

bits 32
global _start

%macro ENTER 0
    push ebp
    mov ebp, esp
    sub esp, 64
%endmacro
%macro LEAVE 0
    mov esp, ebp
    pop ebp
    ret
%endmacro
%macro PRINT 1
    lea ecx, [%1]
    call printf
%endmacro

section .data
menu db 10,'==================================================',10
     db '       SMARTMART POS & INVENTORY SYSTEM',10
     db '==================================================',10
     db '1. New Order',10,'2. View Products',10,'3. Check Inventory',10
     db '4. Restock Product',10,'5. Sales Summary',10,'6. Exit',10,0
menu_prompt db 'Enter option (1-6): ',0
invalid db 'ERROR: Enter a valid whole-number option.',10,0
goodbye db 'Thank you for using SmartMart. Goodbye.',10,0
eof_msg db 10,'Input closed. Exiting safely.',10,0
catalogue_heading db 10,'PRODUCT CATALOGUE',10,'ID  Product     Price',10,0
product_row db '%u   %-10s  RM%u',10,0
burger db 'Burger',0
pizza db 'Pizza',0
coffee db 'Coffee',0
juice db 'Juice',0
cake db 'Cake',0
align 4
names dd burger, pizza, coffee, juice, cake
prices dd 12,18,7,5,10
stock dd 10,8,15,12,6
product_prompt db 'Product ID (1-5, 6 checkout, 0 cancel): ',0
quantity_prompt db 'Quantity (1-999): ',0
cart_prompt db '1. Add Another Item  2. Checkout  3. Cancel Order',10,'Enter cart option: ',0
stock_error db 'ERROR: Insufficient stock for this cart. Enter a smaller quantity.',10,0
no_stock db 'ERROR: No stock available for this product in the current cart.',10,0
quantity_error db 'ERROR: Quantity must be between 1 and 999.',10,0
empty_error db 'ERROR: Cannot checkout an empty cart.',10,0
cancelled db 'Order cancelled. Inventory and sales unchanged.',10,0
cart_heading db 10,'SHOPPING CART',10,'Product     Quantity  Line total',10,0
cart_row db '%-10s  x%u      RM%u',10,0
subtotal_label db 'Subtotal: RM%u',10,0
membership_prompt db 'SmartMart member? (1 yes, 2 no, 0 cancel): ',0
payment_prompt db 'Payment RM (1-999999, 0 cancel): ',0
discount_label db 'Member Discount: RM%u',10,0
total_label db 'Total: RM%u',10,0
payment_label db 'Payment: RM%u',10,0
change_label db 'Change: RM%u',10,0
remaining_label db 'Insufficient payment. Remaining: RM%u. Enter FULL payment again.',10,0
receipt_heading db 10,'==================================================',10,'SMARTMART RECEIPT',10,0
success db 'TRANSACTION SUCCESSFUL',10,0
transaction_label db 'Transaction number: %u',10,0
capacity_error db 'ERROR: Transaction cannot be committed; stock or session limit reached.',10,0
inventory_heading db 10,'CURRENT INVENTORY',10,'ID  Product     Stock',10,0
inventory_row db '%u   %-10s  %u',10,0
restock_prompt db 'Restock product ID (1-5, 0 return): ',0
restock_quantity_prompt db 'Restock quantity (1-999, 0 cancel): ',0
current_stock_label db 'Current Stock: %u',10,0
new_stock_label db 'New Stock: %u',10,0
restock_error db 'ERROR: Stock cannot exceed 999. Enter a smaller restock quantity.',10,0
full_stock db 'Stock is already at the limit of 999. Choose another product.',10,0
restock_cancel db 'Restock cancelled. Stock unchanged.',10,0
summary_heading db 10,'SALES SUMMARY',10,0
count_label db 'Successful Transactions: %u',10,0
sales_label db 'Total Sales: RM%u',10,0

section .bss
cart resd 5
subtotal resd 1
discount resd 1
total resd 1
payment resd 1
change resd 1
sales resd 1
transactions resd 1

section .text
_start:
    ENTER
.menu:
    PRINT menu
    lea ecx, [menu_prompt]
    call read_number
    cmp edx, 2
    je .eof
    test edx, edx
    jnz .invalid
    cmp eax, 1
    jb .invalid
    cmp eax, 6
    ja .invalid
    cmp eax, 6
    je .exit
    cmp eax, 2
    je .products
    cmp eax, 1
    je .order
    cmp eax, 3
    je .inventory
    cmp eax, 4
    je .restock
    call sales_summary
    jmp .menu
.inventory:
    call check_inventory
    jmp .menu
.restock:
    call restock_product
    cmp edx, 2
    je .eof
    jmp .menu
.products:
    call view_products
    jmp .menu
.order:
    call new_order
    cmp edx, 2
    je .eof
    jmp .menu
.invalid:
    PRINT invalid
    jmp .menu
.eof:
    PRINT eof_msg
    jmp .done
.exit:
    PRINT goodbye
.done:
    xor ebx, ebx
    mov eax, 1
    int 0x80

; No arguments. Prints all five rows. Loop index is a stack local,
; retained across output calls.
view_products:
    ENTER
    PRINT catalogue_heading
    mov dword [ebp-4], 0
.loop:
    mov eax, [ebp-4]
    lea ebx, [names]
    mov esi, [ebx+eax*4]
    lea ebx, [prices]
    mov edi, [ebx+eax*4]
    lea edx, [eax+1]
    lea ecx, [product_row]
    call printf
    add dword [ebp-4], 1
    cmp dword [ebp-4], 5
    jb .loop
    LEAVE

; Clear only temporary state. Persistent stock is untouched.
reset_order:
    lea ebx, [cart]
    xor eax, eax
.loop:
    mov dword [ebx+eax*4], 0
    add eax, 1
    cmp eax, 5
    jb .loop
    mov dword [subtotal], 0
    mov dword [discount], 0
    mov dword [total], 0
    mov dword [payment], 0
    mov dword [change], 0
    ret

; EDX=2 on EOF, otherwise zero. No permanent stock changes here.
new_order:
    ENTER
    call reset_order
.select:
    call view_products
    lea ecx, [product_prompt]
    call read_number
    cmp edx, 2
    je .eof
    test edx, edx
    jnz .bad_product
    test eax, eax
    jz .cancel
    cmp eax, 6
    je .checkout
    ja .bad_product
    sub eax, 1
    mov [ebp-4], eax
    lea ebx, [stock]
    lea edi, [cart]
    mov edx, [ebx+eax*4]
    cmp edx, [edi+eax*4]
    jbe .no_stock
.quantity:
    lea ecx, [quantity_prompt]
    call read_number
    cmp edx, 2
    je .eof
    test edx, edx
    jnz .bad_quantity
    cmp eax, 1
    jb .bad_quantity
    cmp eax, 999
    ja .bad_quantity
    mov ecx, [ebp-4]
    lea ebx, [stock]
    mov edx, [ebx+ecx*4]
    lea edi, [cart]
    sub edx, [edi+ecx*4]
    cmp eax, edx
    ja .bad_stock
    add [edi+ecx*4], eax
    lea ebx, [prices]
    imul eax, [ebx+ecx*4]
    add [subtotal], eax
.cart_menu:
    call show_cart
    lea ecx, [cart_prompt]
    call read_number
    cmp edx, 2
    je .eof
    test edx, edx
    jnz .bad_cart
    cmp eax, 1
    je .select
    cmp eax, 2
    je .checkout
    cmp eax, 3
    je .cancel
.bad_cart:
    PRINT invalid
    jmp .cart_menu
.bad_product:
    PRINT invalid
    jmp .select
.bad_quantity:
    PRINT quantity_error
    jmp .quantity
.bad_stock:
    PRINT stock_error
    jmp .quantity
.no_stock:
    PRINT no_stock
    jmp .select
.checkout:
    cmp dword [subtotal], 0
    je .empty
    call checkout
    cmp edx, 2
    je .eof
    cmp edx, 1
    je .cancel
    call reset_order
    xor edx, edx
    LEAVE
.empty:
    PRINT empty_error
    jmp .select
.cancel:
    call reset_order
    PRINT cancelled
    xor edx, edx
    LEAVE
.eof:
    call reset_order
    mov edx, 2
    LEAVE

; Print nonzero lines using price*quantity, then the stored subtotal.
show_cart:
    ENTER
    PRINT cart_heading
    mov dword [ebp-4], 0
.loop:
    mov eax, [ebp-4]
    lea ebx, [cart]
    mov esi, [ebx+eax*4]
    test esi, esi
    jz .next
    lea ebx, [prices]
    mov edi, [ebx+eax*4]
    imul edi, esi
    lea ebx, [names]
    mov edx, [ebx+eax*4]
    lea ecx, [cart_row]
    call printf
.next:
    add dword [ebp-4], 1
    cmp dword [ebp-4], 5
    jb .loop
    mov edx, [subtotal]
    PRINT subtotal_label
    LEAVE

; Returns EDX=0 committed, 1 cancelled/rejected, 2 EOF.
; Payment retries replace the offered amount; they are not partial deposits.
checkout:
    ENTER
    call show_cart
.membership:
    lea ecx, [membership_prompt]
    call read_number
    cmp edx, 2
    je .eof
    test edx, edx
    jnz .bad_member
    test eax, eax
    jz .cancel
    cmp eax, 1
    je .member
    cmp eax, 2
    jne .bad_member
    mov dword [discount], 0
    jmp .calculate
.member:
    mov eax, [subtotal]
    xor edx, edx
    mov ecx, 10
    div ecx                     ; whole-RM discount, rounded down
    mov [discount], eax
.calculate:
    mov eax, [subtotal]
    sub eax, [discount]
    mov [total], eax
    mov edx, [discount]
    PRINT discount_label
    mov edx, [total]
    PRINT total_label
    ; Reject cumulative overflow before soliciting payment.
    mov eax, [sales]
    add eax, [total]
    jc .capacity
    cmp eax, 999999999
    ja .capacity
    cmp dword [transactions], 999999
    jae .capacity
.payment:
    lea ecx, [payment_prompt]
    call read_number
    cmp edx, 2
    je .eof
    test edx, edx
    jnz .bad_payment
    test eax, eax
    jz .cancel
    cmp eax, [total]
    jb .insufficient
    mov [payment], eax
    sub eax, [total]
    mov [change], eax
    call commit_transaction
    test eax, eax
    jnz .capacity
    call print_receipt
    xor edx, edx
    LEAVE
.bad_member:
    PRINT invalid
    jmp .membership
.bad_payment:
    PRINT invalid
    jmp .payment
.insufficient:
    mov edx, [total]
    sub edx, eax
    PRINT remaining_label
    jmp .payment
.capacity:
    PRINT capacity_error
.cancel:
    mov edx, 1
    LEAVE
.eof:
    mov edx, 2
    LEAVE

; No calls: preflight EVERY check before changing ANY persistent state.
; EAX=0 success, 1 rejected. No concurrent writers in this application.
commit_transaction:
    mov esi, [sales]
    add esi, [total]
    jc .reject
    cmp esi, 999999999
    ja .reject
    cmp dword [transactions], 999999
    jae .reject
    lea ebx, [stock]
    lea edi, [cart]
    xor ecx, ecx
.check:
    mov eax, [edi+ecx*4]
    cmp eax, [ebx+ecx*4]
    ja .reject
    add ecx, 1
    cmp ecx, 5
    jb .check
    xor ecx, ecx
.commit:
    mov eax, [edi+ecx*4]
    sub [ebx+ecx*4], eax
    add ecx, 1
    cmp ecx, 5
    jb .commit
    mov [sales], esi
    add dword [transactions], 1
    xor eax, eax
    ret
.reject:
    mov eax, 1
    ret

print_receipt:
    ENTER
    PRINT receipt_heading
    call show_cart
    mov edx, [discount]
    PRINT discount_label
    mov edx, [total]
    PRINT total_label
    mov edx, [payment]
    PRINT payment_label
    mov edx, [change]
    PRINT change_label
    mov edx, [transactions]
    PRINT transaction_label
    PRINT success
    LEAVE

check_inventory:
    ENTER
    PRINT inventory_heading
    mov dword [ebp-4], 0
.loop:
    mov eax, [ebp-4]
    lea ebx, [stock]
    mov edi, [ebx+eax*4]
    lea ebx, [names]
    mov esi, [ebx+eax*4]
    lea edx, [eax+1]
    PRINT inventory_row
    add dword [ebp-4], 1
    cmp dword [ebp-4], 5
    jb .loop
    LEAVE

; EDX=2 EOF, zero on return. ADD only after range/capacity checks.
restock_product:
    ENTER
.select:
    call check_inventory
    lea ecx, [restock_prompt]
    call read_number
    cmp edx, 2
    je .eof
    test edx, edx
    jnz .bad_product
    test eax, eax
    jz .done
    cmp eax, 5
    ja .bad_product
    sub eax, 1
    mov [ebp-4], eax
    lea ebx, [stock]
    mov edx, [ebx+eax*4]
    cmp edx, 999
    jae .full
    PRINT current_stock_label
.quantity:
    lea ecx, [restock_quantity_prompt]
    call read_number
    cmp edx, 2
    je .eof
    test edx, edx
    jnz .bad_quantity
    test eax, eax
    jz .cancel
    cmp eax, 999
    ja .bad_quantity
    mov ecx, [ebp-4]
    lea ebx, [stock]
    mov edx, [ebx+ecx*4]
    add edx, eax
    cmp edx, 999
    ja .too_much
    mov [ebx+ecx*4], edx
    PRINT new_stock_label
    jmp .done
.bad_product:
    PRINT invalid
    jmp .select
.bad_quantity:
    PRINT quantity_error
    jmp .quantity
.too_much:
    PRINT restock_error
    jmp .quantity
.full:
    PRINT full_stock
    jmp .select
.cancel:
    PRINT restock_cancel
.done:
    xor edx, edx
    LEAVE
.eof:
    mov edx, 2
    LEAVE

sales_summary:
    ENTER
    PRINT summary_heading
    mov edx, [transactions]
    PRINT count_label
    mov edx, [sales]
    PRINT sales_label
    LEAVE

; RCX = prompt. EAX = 0..999999 when EDX=0.
; EDX=1 invalid line; EDX=2 EOF (including an unterminated last line).
; Accept 1..6 ASCII digits, no whitespace/signs. Consume rejected lines
; fully so excess characters never become a different menu selection.
; Native Linux terminal input ends each line with LF.
read_number:
    ENTER
    call printf
    mov dword [ebp-4], 0
    mov dword [ebp-8], 0
    mov dword [ebp-12], 0
.read:
    call getchar
    cmp eax, -1
    je .eof
    cmp eax, 10
    je .end
    cmp dword [ebp-12], 0
    jne .read
    cmp eax, '0'
    jb .bad
    cmp eax, '9'
    ja .bad
    cmp dword [ebp-8], 6
    jae .bad
    sub eax, '0'
    imul edx, [ebp-4], 10
    add eax, edx
    mov [ebp-4], eax
    add dword [ebp-8], 1
    jmp .read
.bad:
    mov dword [ebp-12], 1
    jmp .read
.end:
    cmp dword [ebp-8], 0
    je .invalid
    cmp dword [ebp-12], 0
    jne .invalid
    mov eax, [ebp-4]
    xor edx, edx
    LEAVE
.invalid:
    xor eax, eax
    mov edx, 1
    LEAVE
.eof:
    xor eax, eax
    mov edx, 2
    LEAVE

; Internal one-byte Linux console I/O; no C runtime is required.
section .bss
input_byte resb 1
output_byte resb 1
section .text
getchar:
    push ebx
    push ecx
    push edx
    mov eax, 3                  ; sys_read
    xor ebx, ebx                ; stdin
    mov ecx, input_byte
    mov edx, 1
    int 0x80
    cmp eax, 1
    jne .closed
    movzx eax, byte [input_byte]
    jmp .return
.closed:
    mov eax, -1
.return:
    pop edx
    pop ecx
    pop ebx
    ret

putchar:
    pushad
    mov [output_byte], al
    mov eax, 4                  ; sys_write
    mov ebx, 1                  ; stdout
    mov ecx, output_byte
    mov edx, 1
    int 0x80
    popad
    ret

; EAX=unsigned integer; preserve registers and use a stack digit buffer.
print_uint:
    pushad
    sub esp, 16
    lea edi, [esp+16]
    xor ecx, ecx
    mov ebx, 10
.convert:
    xor edx, edx
    div ebx
    add dl, '0'
    dec edi
    mov [edi], dl
    inc ecx
    test eax, eax
    jnz .convert
.emit:
    mov al, [edi]
    call putchar
    inc edi
    dec ecx
    jnz .emit
    add esp, 16
    popad
    ret

; Trusted format strings only. No external format string input is accepted.
printf:
    pushad
    push edi
    push esi
    push edx
    mov ebp, ecx                ; format cursor
    mov edi, esp                ; argument cursor
.scan:
    mov al, [ebp]
    test al, al
    jz .finish
    inc ebp
    cmp al, '%'
    je .specifier
    call putchar
    jmp .scan
.specifier:
    xor ebx, ebx                ; optional left-aligned width
    cmp byte [ebp], '-'
    jne .width
    inc ebp
.width:
    movzx eax, byte [ebp]
    cmp al, '0'
    jb .type
    cmp al, '9'
    ja .type
    imul ebx, ebx, 10
    sub eax, '0'
    add ebx, eax
    inc ebp
    jmp .width
.type:
    mov al, [ebp]
    inc ebp
    cmp al, 's'
    je .string
    cmp al, 'u'
    je .unsigned
    call putchar               ; literal %% and unsupported static specifier
    jmp .scan
.unsigned:
    mov eax, [edi]
    add edi, 4
    call print_uint
    jmp .scan
.string:
    mov esi, [edi]
    add edi, 4
    xor edx, edx
.string_loop:
    mov al, [esi]
    test al, al
    jz .padding
    call putchar
    inc esi
    inc edx
    jmp .string_loop
.padding:
    sub ebx, edx
    jle .scan
.pad_loop:
    mov al, ' '
    call putchar
    dec ebx
    jnz .pad_loop
    jmp .scan
.finish:
    add esp, 12
    popad
    ret

section .note.GNU-stack noalloc noexec nowrite progbits
