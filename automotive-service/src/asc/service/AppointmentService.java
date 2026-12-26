package asc.service;

import java.util.ArrayList;
import java.util.List;

import asc.filehandler.AppointmentFileHandler;
import asc.model.Appointment;
import asc.model.AppointmentStatus;
import asc.model.Role;
import asc.model.ServiceType;
import asc.model.User;
import asc.utility.IdGenerator;
import asc.utility.ValidationUtil;

public class AppointmentService {
    private final AppointmentFileHandler appointmentFileHandler = new AppointmentFileHandler();
    private final PriceService priceService = new PriceService();

    public List<Appointment> getAllAppointments() {
        return appointmentFileHandler.loadAppointments();
    }

    public List<Appointment> getAppointmentsForCustomer(String username) {
        List<Appointment> result = new ArrayList<>();
        for (Appointment appointment : getAllAppointments()) {
            if (appointment.getCustomerUsername().equalsIgnoreCase(username)) {
                result.add(appointment);
            }
        }
        return result;
    }

    public List<Appointment> getAppointmentsForTechnician(String username) {
        List<Appointment> result = new ArrayList<>();
        for (Appointment appointment : getAllAppointments()) {
            if (appointment.getTechnicianUsername().equalsIgnoreCase(username)) {
                result.add(appointment);
            }
        }
        return result;
    }

    public List<Appointment> searchAppointments(String keyword, AppointmentStatus status) {
        List<Appointment> result = new ArrayList<>();
        String safeKeyword = keyword == null ? "" : keyword.trim().toLowerCase();
        for (Appointment appointment : getAllAppointments()) {
            boolean matchesKeyword = safeKeyword.isEmpty()
                    || appointment.getAppointmentId().toLowerCase().contains(safeKeyword)
                    || appointment.getCustomerUsername().toLowerCase().contains(safeKeyword)
                    || appointment.getTechnicianUsername().toLowerCase().contains(safeKeyword)
                    || appointment.getServiceType().getDisplayName().toLowerCase().contains(safeKeyword);
            boolean matchesStatus = status == null || appointment.getStatus() == status;
            if (matchesKeyword && matchesStatus) {
                result.add(appointment);
            }
        }
        return result;
    }

    public Appointment createAppointment(String date, String customerUsername, ServiceType serviceType,
            String technicianUsername, String createdBy) {
        if (!ValidationUtil.isValidDate(date)) {
            throw new IllegalArgumentException("Date must use the format YYYY-MM-DD.");
        }
        if (ValidationUtil.isBlank(customerUsername)) {
            throw new IllegalArgumentException("Customer must be selected.");
        }
        boolean hasTechnician = !ValidationUtil.isBlank(technicianUsername);
        if (hasTechnician && !isTechnicianAvailable(technicianUsername, date, null)) {
            throw new IllegalArgumentException("Selected technician is already assigned on that date.");
        }

        List<Appointment> appointments = getAllAppointments();
        List<String> ids = new ArrayList<>();
        for (Appointment appointment : appointments) {
            ids.add(appointment.getAppointmentId());
        }
        String appointmentId = IdGenerator.nextId("APPT-", ids);
        Appointment appointment = new Appointment(appointmentId, date, customerUsername, serviceType,
                hasTechnician ? technicianUsername.trim() : "Unassigned",
                hasTechnician ? AppointmentStatus.ASSIGNED : AppointmentStatus.PENDING,
                priceService.getPrice(serviceType), "Awaiting service", createdBy);
        appointments.add(appointment);
        appointmentFileHandler.saveAppointments(appointments);
        return appointment;
    }

    public void updateAppointmentStatus(String appointmentId, AppointmentStatus status, String note, String technicianUser) {
        List<Appointment> appointments = getAllAppointments();
        for (Appointment appointment : appointments) {
            if (appointment.getAppointmentId().equalsIgnoreCase(appointmentId)) {
                if (!ValidationUtil.isBlank(technicianUser)
                        && !appointment.getTechnicianUsername().equalsIgnoreCase(technicianUser)) {
                    throw new IllegalArgumentException("You can only update appointments assigned to you.");
                }
                appointment.setStatus(status);
                if (!ValidationUtil.isBlank(note)) {
                    appointment.setDiagnosisNotes(note.trim());
                }
                appointmentFileHandler.saveAppointments(appointments);
                return;
            }
        }
        throw new IllegalArgumentException("Appointment not found.");
    }

    public void reassignTechnician(String appointmentId, String technicianUsername, String newDate) {
        List<Appointment> appointments = getAllAppointments();
        for (Appointment appointment : appointments) {
            if (appointment.getAppointmentId().equalsIgnoreCase(appointmentId)) {
                String targetDate = ValidationUtil.isBlank(newDate) ? appointment.getAppointmentDate() : newDate.trim();
                if (!isTechnicianAvailable(technicianUsername, targetDate, appointmentId)) {
                    throw new IllegalArgumentException("Technician is not available for that date.");
                }
                appointment.setTechnicianUsername(technicianUsername.trim());
                appointment.setAppointmentDate(targetDate);
                appointment.setStatus(AppointmentStatus.ASSIGNED);
                appointmentFileHandler.saveAppointments(appointments);
                return;
            }
        }
        throw new IllegalArgumentException("Appointment not found.");
    }

    public boolean isTechnicianAvailable(String technicianUsername, String date, String ignoreAppointmentId) {
        for (Appointment appointment : getAllAppointments()) {
            boolean sameAppointment = ignoreAppointmentId != null
                    && appointment.getAppointmentId().equalsIgnoreCase(ignoreAppointmentId);
            if (!sameAppointment
                    && appointment.getTechnicianUsername().equalsIgnoreCase(technicianUsername)
                    && appointment.getAppointmentDate().equalsIgnoreCase(date)
                    && appointment.getStatus() != AppointmentStatus.CANCELLED
                    && appointment.getStatus() != AppointmentStatus.COMPLETED) {
                return false;
            }
        }
        return true;
    }

    public Object[][] toTableRows(List<Appointment> appointments) {
        Object[][] rows = new Object[appointments.size()][8];
        for (int i = 0; i < appointments.size(); i++) {
            Appointment appointment = appointments.get(i);
            rows[i][0] = appointment.getAppointmentId();
            rows[i][1] = appointment.getAppointmentDate();
            rows[i][2] = appointment.getCustomerUsername();
            rows[i][3] = appointment.getServiceType().getDisplayName();
            rows[i][4] = appointment.getTechnicianUsername();
            rows[i][5] = appointment.getStatus().getDisplayName();
            rows[i][6] = String.format("RM %.2f", appointment.getAmount());
            rows[i][7] = appointment.getDiagnosisNotes();
        }
        return rows;
    }

    public List<User> getAssignableTechnicians(List<User> users) {
        List<User> technicians = new ArrayList<>();
        for (User user : users) {
            if (user.getRole() == Role.TECHNICIAN) {
                technicians.add(user);
            }
        }
        return technicians;
    }
}
